//! What a package declares in `vis-extension.json` (`contract/schema/extension.json`), read once.

use super::{
    approval::Programs,
    bad,
    session::{grants, services::contracts::broken_part},
};
use serde::{Deserialize, de::IgnoredAny};
use serde_json::Value;
use std::{collections::BTreeMap, io, ops::Deref};
use vis_contract::{
    extension::{
        self, Grant, JsonType, Keybinding, Manifest, ManifestImplementations, ParameterTypes,
        SettingCallbacks, Skill,
    },
    foreign::given,
    open::Object,
};

/// Top-level keys that moved into `permissions`.
pub(in crate::host::extensions) const MOVED: [&str; 4] =
    ["grants", "env", "executables", "unjailed"];

/// A declaration that follows the contract and whose permissions are checked.
#[derive(Clone, Debug, PartialEq)]
pub(in crate::host) struct Declaration {
    /// The JSON that its author wrote.
    pub json: Value,
    known: Manifest,
    pub permissions: Permissions,
    pub settings: Vec<Setting>,
}

impl Deref for Declaration {
    type Target = Manifest;

    fn deref(&self) -> &Manifest {
        &self.known
    }
}

/// A declaration for a test, which names only the fields that matter to it.
#[cfg(test)]
pub(in crate::host) fn declared(json: Value) -> Declaration {
    Declaration::read(filled(json)).unwrap()
}

/// The JSON of such a declaration, with the fields that each one must have.
#[cfg(test)]
pub(in crate::host) fn filled(json: Value) -> Value {
    let mut row = over(
        serde_json::json!({"contract_version":2, "name":"fixture", "description":"A fixture.",
            "tools":[], "implementations":{"fixture":"fixture.src"}}),
        json,
    );
    let groups = row.get_mut("groups").and_then(Value::as_array_mut);
    let methods = groups
        .into_iter()
        .flatten()
        .map(|group| &mut group["methods"]);
    for tools in methods.collect::<Vec<_>>() {
        fill_tools(tools);
    }
    fill_tools(&mut row["tools"]);
    row
}

#[cfg(test)]
fn fill_tools(tools: &mut Value) {
    for tool in tools.as_array_mut().into_iter().flatten() {
        *tool = filled_tool(tool.take());
    }
}

/// The JSON of a tool for a test, which names only the fields that matter to it.
#[cfg(test)]
pub(in crate::host) fn filled_tool(json: Value) -> Value {
    let defaults =
        serde_json::json!({"id":"tool", "doc":"A tool.", "parameters":[], "result":true});
    let mut tool = over(defaults, json);
    for row in tool["parameters"].as_array_mut().into_iter().flatten() {
        let defaults = serde_json::json!({"type":"string", "required":false});
        *row = over(defaults, row.take());
    }
    tool
}

#[cfg(test)]
fn over(mut defaults: Value, given: Value) -> Value {
    let Value::Object(given) = given else {
        panic!("a fixture is an object");
    };
    defaults.as_object_mut().unwrap().extend(given);
    defaults
}

/// `null` or a list must not count as a package that asks for nothing.
#[derive(Deserialize)]
struct Asked {
    #[serde(default, rename = "permissions", deserialize_with = "given")]
    _permissions: Option<BTreeMap<String, IgnoredAny>>,
}

impl Declaration {
    /// Refuse a declaration of another shape, or one that still has the old permission keys.
    pub(crate) fn read(json: Value) -> io::Result<Self> {
        if MOVED.iter().any(|key| json.get(key).is_some()) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "grants/env/executables/unjailed moved into permissions (files/env/executables). Update vis-extension.json.",
            ));
        }
        if !json.is_object() {
            return Err(bad("Use a package declaration object."));
        }
        let broken = |error: &dyn std::fmt::Display| {
            let part = broken_part(&json).unwrap_or_else(|| "The declaration".to_owned());
            let text = format!(
                "vis-extension.json: {error}. {part} does not follow the extension contract."
            );
            io::Error::new(io::ErrorKind::InvalidData, text)
        };
        Asked::deserialize(&json).map_err(|error| broken(&error))?;
        let mut known = Manifest::deserialize(&json).map_err(|error| broken(&error))?;
        let permissions = Permissions::check(known.permissions.take().unwrap_or_default())?;
        let settings = known.settings.take().into_iter().flatten();
        let settings = settings.map(Setting::read).collect::<Result<_, _>>();
        let settings = settings.map_err(|error| broken(&error))?;
        Ok(Self {
            json,
            known,
            permissions,
            settings,
        })
    }

    /// The declaration of a source file whose runtime did not answer yet. It has nothing.
    pub(crate) fn unread() -> Self {
        let implementations = ManifestImplementations::default();
        Self {
            json: Value::Null,
            known: Manifest::new(0, String::new(), String::new(), Vec::new(), implementations),
            permissions: Permissions::default(),
            settings: Vec::new(),
        }
    }

    /// Each tool, with the namespace of its group.
    pub(crate) fn all_tools(&self) -> impl Iterator<Item = (Option<&str>, &extension::Tool)> {
        let plain = self.tools.iter().map(|tool| (None, tool));
        let grouped = self.groups.iter().flatten().flat_map(|group| {
            let namespace = Some(group.namespace.as_str());
            group.methods.iter().map(move |tool| (namespace, tool))
        });
        plain.chain(grouped)
    }

    /// Nothing but tools: no other name that a worker could bind.
    #[cfg(unix)]
    pub(crate) fn has_only_tools(&self) -> bool {
        self.groups.iter().flatten().next().is_none()
            && self.context.is_none()
            && self.activation.is_none()
            && self.providers.iter().flatten().next().is_none()
            && self.own_callbacks().next().is_none()
    }

    /// The names of the callbacks that a worker can bind, besides its tools.
    pub(crate) fn callbacks(&self) -> impl Iterator<Item = String> {
        ["activation", "context"]
            .into_iter()
            .map(str::to_owned)
            .chain(self.own_callbacks())
    }

    /// The callbacks that have an ID.
    fn own_callbacks(&self) -> impl Iterator<Item = String> {
        let hooks = self.hooks.iter().flatten().map(|row| &row.id);
        let commands = self.slash_commands.iter().flatten().map(|row| &row.name);
        let apps = self.apps.iter().flatten().map(|row| &row.key);
        let actions = self.app_actions.iter().flatten().map(|row| &row.id);
        let automations = self.automations.iter().flatten().map(|row| &row.key);
        let keys = self
            .keybindings
            .iter()
            .flatten()
            .filter_map(|row| match row {
                Keybinding::HandlerKeybinding(row) => Some(&row.key),
                Keybinding::KeybindingRow(_) => None,
            });
        let filters = self.network_filters.iter().flatten().enumerate();
        let settings = self.settings.iter().flat_map(|row| {
            let slots = SettingSlot::ALL.iter();
            let declared = slots.filter(|slot| row.handler(**slot).is_some());
            declared.map(|slot| row.target(*slot))
        });
        let named = |kind: &'static str| move |id: &String| format!("{kind}/{id}");
        hooks
            .map(named("hooks"))
            .chain(commands.map(named("slash_commands")))
            .chain(apps.map(named("apps")))
            .chain(actions.map(named("app_actions")))
            .chain(automations.map(named("automations")))
            .chain(keys.map(named("keybindings")))
            .chain(filters.map(|(at, _)| format!("network_filters/{at}")))
            .chain(settings)
    }
}

/// The checked permissions of a package. It has nothing that it does not name.
#[derive(Clone, Debug, Default, PartialEq)]
pub(in crate::host) struct Permissions {
    /// The file permissions of the extension worker itself.
    pub files: Vec<Grant>,
    /// The environment names that the worker may read.
    pub env: Option<Vec<String>>,
    pub executables: Programs,
}

impl Permissions {
    fn check(row: extension::Permissions) -> io::Result<Self> {
        let files = row.files.unwrap_or_default();
        files.iter().try_for_each(grants::check)?;
        Ok(Self {
            files,
            env: row.env,
            executables: Programs::check(row.executables.unwrap_or_default())?,
        })
    }
}

/// Whether an argument can have this value.
pub(crate) fn accepts(types: &ParameterTypes, value: &Value) -> bool {
    let kinds = match types {
        ParameterTypes::Text(kind) => std::slice::from_ref(kind),
        ParameterTypes::List(kinds) => kinds,
    };
    kinds.iter().any(|kind| match kind {
        JsonType::Null => value.is_null(),
        JsonType::Boolean => value.is_boolean(),
        JsonType::Integer => value.is_i64() || value.is_u64(),
        JsonType::Number => value.is_number(),
        JsonType::String => value.is_string(),
        JsonType::Array => value.is_array(),
        JsonType::Object => value.is_object(),
    })
}

/// The directory of a skill.
pub(crate) fn skill_path(skill: &Skill) -> &str {
    match skill {
        Skill::Text(path) => path,
        Skill::Object(row) => &row.path,
    }
}

/// The skill has a switch of its own in the settings.
pub(crate) fn has_setting(skill: &Skill) -> bool {
    match skill {
        Skill::Text(_) => true,
        Skill::Object(row) => row.settings != Some(false),
    }
}

vis_contract::vocabulary! {
    /// A function that a worker binds for a setting.
    SettingSlot {
        Read => "read",
        Write => "write",
        OnChange => "on_change",
    }
}

/// A setting: its callbacks, and the row from which `vis_config::SettingSpec` reads the setting.
#[derive(Clone, Debug, PartialEq)]
pub(in crate::host) struct Setting {
    pub row: Value,
    callbacks: SettingCallbacks,
}

impl Deref for Setting {
    type Target = SettingCallbacks;

    fn deref(&self) -> &SettingCallbacks {
        &self.callbacks
    }
}

impl Setting {
    fn read(row: Object) -> serde_json::Result<Self> {
        let row = Value::Object(row);
        let callbacks = SettingCallbacks::deserialize(&row)?;
        Ok(Self { row, callbacks })
    }

    pub(crate) fn handler(&self, slot: SettingSlot) -> Option<&str> {
        let handler = match slot {
            SettingSlot::Read => &self.read,
            SettingSlot::Write => &self.write,
            SettingSlot::OnChange => &self.on_change,
        };
        handler.as_deref()
    }

    /// The name under which a worker binds the function of `slot`.
    pub(crate) fn target(&self, slot: SettingSlot) -> String {
        format!("settings/{}/{}", self.id, slot.wire())
    }

    /// The extension keeps the value, and Vis asks it.
    pub(crate) const fn is_external(&self) -> bool {
        self.callbacks.read.is_some() && self.callbacks.write.is_some()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn each_valid_declaration_of_the_contract_is_read() {
        for name in ["extension-declaration", "extension-v2"] {
            let json = vis_testkit::load_fixture(name);
            let read = Declaration::read(json.clone()).unwrap();
            assert_eq!(read.json, json, "{name}");
            assert_eq!(json["name"], read.name, "{name}");
        }
    }

    #[test]
    fn an_unknown_key_of_a_preset_is_refused_by_its_name() {
        let read = |preset: Value| {
            let provider = json!({"id":"example","label":"Example","preset":preset});
            Declaration::read(filled(json!({"providers":[provider]})))
        };
        let known = json!({"base_url":"https://models.example/v1", "is_hidden":true,
            "network":{"ttft_timeout_ms":60_000}});
        let declaration = read(known).unwrap();
        let provider = declaration.providers.iter().flatten().next().unwrap();
        assert_eq!(provider.preset.as_ref().unwrap().is_hidden, Some(true));
        let error = read(json!({"base-url":"https://models.example/v1"})).unwrap_err();
        let error = error.to_string();
        assert!(
            error.contains("unknown field `base-url`")
                && error.contains("Entry 1 of \"providers\""),
            "{error}"
        );
    }

    #[test]
    fn a_wrong_type_in_the_permissions_is_refused_and_grants_nothing() {
        for permissions in [
            Value::Null,
            json!([]),
            json!([[{"path":"~/data","mode":"read","reason":"Read data."}]]),
            json!({"files":null}),
            json!({"files":{}}),
            json!({"files":[{"path":"~/data","mode":"write","reason":"Write data."}]}),
            json!({"files":[{"path":"~/data","mode":"read"}]}),
            json!({"env":"PATH"}),
            json!({"env":[1]}),
            json!({"executables":["git"]}),
            json!({"executables":{"git":{"reason":"Read history.","jail":"false"}}}),
        ] {
            let json = filled(json!({"permissions":permissions}));
            assert!(Declaration::read(json).is_err(), "{permissions}");
        }
        assert_eq!(declared(json!({})).permissions, Permissions::default());
        assert!(Declaration::read(json!(["fixture"])).is_err());
    }
}
