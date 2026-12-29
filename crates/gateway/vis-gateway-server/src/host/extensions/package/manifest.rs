//! What a package declares in `vis-extension.json` (`contract/schema/extension.json`), read once.

use super::{approval::Programs, bad, session::grants::Grant};
use serde::{Deserialize, Deserializer, Serialize, de::DeserializeOwned, de::Error as _};
use serde_json::Value;
use std::{collections::BTreeMap, io, ops::Deref};
use vis_contract::{foreign, view::AppSurfaces};
use vis_gateway_core::{automation, extensions::DeclaredPreset};

/// Top-level keys that moved into `permissions`.
pub(in crate::host::extensions) const MOVED: [&str; 4] =
    ["grants", "env", "executables", "unjailed"];

/// A part of a declaration, and the JSON that its author wrote.
#[derive(Clone, Debug, Default, PartialEq)]
pub(in crate::host) struct Whole<T> {
    pub json: Value,
    known: T,
}

impl<T> Deref for Whole<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.known
    }
}

impl<'de, T: DeserializeOwned> Deserialize<'de> for Whole<T> {
    fn deserialize<D: Deserializer<'de>>(source: D) -> Result<Self, D::Error> {
        let json = Value::deserialize(source)?;
        let known = T::deserialize(&json).map_err(D::Error::custom)?;
        Ok(Self { json, known })
    }
}

pub(in crate::host) type Declaration = Whole<Manifest>;

#[cfg(test)]
pub(in crate::host) fn declared(json: Value) -> Declaration {
    Declaration::read(json).unwrap()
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
        let known = Manifest::deserialize(&json).map_err(|error| {
            let text =
                format!("vis-extension.json does not follow the extension contract: {error}");
            io::Error::new(io::ErrorKind::InvalidData, text)
        })?;
        Ok(Self { json, known })
    }
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub(in crate::host) struct Manifest {
    pub name: String,
    pub version: Option<String>,
    pub contract_version: Option<u64>,
    pub description: Option<String>,
    pub category: Option<String>,
    pub alias: Option<String>,
    /// Only a discovered file names its runtime, not a package.
    #[serde(deserialize_with = "foreign::given")]
    pub runtime: Option<Value>,
    pub prompt: Option<String>,
    pub prompt_audience: Option<Audience>,
    pub activation: Option<Callback>,
    pub context: Option<Callback>,
    #[serde(deserialize_with = "object")]
    pub permissions: Permissions,
    pub implementations: BTreeMap<String, Implementation>,
    pub tools: Option<Vec<Whole<Tool>>>,
    pub groups: Vec<Group>,
    pub skills: Vec<Skill>,
    pub settings: Vec<Whole<Setting>>,
    pub hooks: Vec<Hook>,
    pub slash_commands: Vec<SlashCommand>,
    pub keybindings: Vec<Keybinding>,
    pub apps: Vec<App>,
    pub app_actions: Vec<AppAction>,
    pub automations: Vec<automation::Declared>,
    pub providers: Vec<Whole<Provider>>,
    pub network_filters: Vec<Callback>,
}

impl Manifest {
    /// Each tool, with the namespace of its group.
    pub(crate) fn all_tools(&self) -> impl Iterator<Item = (Option<&str>, &Whole<Tool>)> {
        let plain = self.tools.iter().flatten().map(|tool| (None, tool));
        let grouped = self.groups.iter().flat_map(|group| {
            let namespace = group.namespace.as_deref();
            group.methods.iter().map(move |tool| (namespace, tool))
        });
        plain.chain(grouped)
    }

    /// Nothing but tools: no other name that a worker could bind.
    #[cfg(unix)]
    pub(crate) fn has_only_tools(&self) -> bool {
        self.groups.is_empty()
            && self.hooks.is_empty()
            && self.slash_commands.is_empty()
            && self.apps.is_empty()
            && self.app_actions.is_empty()
            && self.automations.is_empty()
            && self.keybindings.is_empty()
            && self.network_filters.is_empty()
            && self.providers.is_empty()
            && self.settings.iter().all(|row| !row.has_handler())
            && self.context.is_none()
            && self.activation.is_none()
    }

    /// The names of the callbacks that a worker can bind, besides its tools.
    pub(crate) fn callbacks(&self) -> impl Iterator<Item = String> {
        let named = |kind: &'static str| move |id: &String| format!("{kind}/{id}");
        let keys = self.keybindings.iter().filter(|row| row.handler.is_some());
        let settings = self.settings.iter().flat_map(|row| {
            let slots = ["read", "write", "on_change"];
            let declared = slots.into_iter().filter(|slot| row.handler(slot).is_some());
            declared.map(|slot| format!("settings/{}/{slot}", row.id))
        });
        ["activation", "context"]
            .into_iter()
            .map(str::to_owned)
            .chain(self.hooks.iter().map(|row| &row.id).map(named("hooks")))
            .chain(
                self.slash_commands
                    .iter()
                    .map(|row| &row.name)
                    .map(named("slash_commands")),
            )
            .chain(self.apps.iter().map(|row| &row.key).map(named("apps")))
            .chain(
                self.app_actions
                    .iter()
                    .map(|row| &row.id)
                    .map(named("app_actions")),
            )
            .chain(
                self.automations
                    .iter()
                    .map(|row| &row.key)
                    .map(named("automations")),
            )
            .chain(keys.map(|row| &row.key).map(named("keybindings")))
            .chain((0..self.network_filters.len()).map(|at| format!("network_filters/{at}")))
            .chain(settings)
    }
}

/// The sessions that get the prompt of an extension.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(in crate::host) enum Audience {
    All,
    Leader,
    Subagent,
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
#[serde(default)]
pub(in crate::host) struct Permissions {
    /// The file permissions of the extension worker itself.
    pub files: Vec<Grant>,
    /// The environment names that the worker may read.
    pub env: Option<Vec<String>>,
    pub executables: Programs,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(untagged)]
pub(in crate::host) enum Implementation {
    /// The file that a runtime starts, with an optional `#` part.
    Entry(String),
    Native {
        entry: String,
        protocol: ProtocolRange,
    },
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProtocolRange {
    pub min: u8,
    pub max: u8,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Callback {
    pub handler: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Group {
    pub namespace: Option<String>,
    pub methods: Vec<Whole<Tool>>,
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
pub(in crate::host) struct Tool {
    pub id: String,
    #[serde(default)]
    pub doc: String,
    #[serde(default)]
    pub parameters: Vec<Parameter>,
    pub contract: Option<Callable>,
    #[serde(default)]
    pub hidden: bool,
    pub activity: Option<Activity>,
}

/// The signature that a runtime read from the source of a loose tool.
#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Callable {
    pub parameters: Vec<CallableParameter>,
}

/// The prompt shows the fields in this order.
#[expect(clippy::struct_excessive_bools, reason = "the runtime sends them")]
#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub(in crate::host) struct CallableParameter {
    pub name: String,
    pub required: bool,
    pub kind: vis_contract::runtime::ParameterKind,
    pub has_default: bool,
    pub default_is_none: bool,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Activity {
    pub presenter: vis_contract::activity::Presenter,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Parameter {
    pub name: String,
    #[serde(rename = "type", default)]
    pub kinds: Kinds,
    #[serde(default)]
    pub required: bool,
    #[serde(default, deserialize_with = "present")]
    pub default: Option<Value>,
    #[serde(default)]
    pub aliases: Vec<String>,
}

/// Serde also fills a struct from an array.
fn object<'de, T: DeserializeOwned, D: Deserializer<'de>>(source: D) -> Result<T, D::Error> {
    let row = serde_json::Map::deserialize(source)?;
    T::deserialize(Value::Object(row)).map_err(D::Error::custom)
}

/// A value that is there, also when it is null.
fn present<'de, D: Deserializer<'de>>(source: D) -> Result<Option<Value>, D::Error> {
    Value::deserialize(source).map(Some)
}

/// The JSON types that an argument can have. Without a type no value fits.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(untagged)]
pub(in crate::host) enum Kinds {
    One(Kind),
    Any(Vec<Kind>),
}

impl Default for Kinds {
    fn default() -> Self {
        Self::Any(Vec::new())
    }
}

impl Kinds {
    pub(crate) fn accept(&self, value: &Value) -> bool {
        self.all().iter().any(|kind| kind.accepts(value))
    }

    fn all(&self) -> &[Kind] {
        match self {
            Self::One(kind) => std::slice::from_ref(kind),
            Self::Any(kinds) => kinds,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(in crate::host) enum Kind {
    Null,
    Boolean,
    Integer,
    Number,
    String,
    Array,
    Object,
}

impl Kind {
    fn accepts(self, value: &Value) -> bool {
        match self {
            Self::Null => value.is_null(),
            Self::Boolean => value.is_boolean(),
            Self::Integer => value.is_i64() || value.is_u64(),
            Self::Number => value.is_number(),
            Self::String => value.is_string(),
            Self::Array => value.is_array(),
            Self::Object => value.is_object(),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(untagged)]
pub(in crate::host) enum Skill {
    Path(String),
    Row {
        path: String,
        settings: Option<bool>,
    },
}

impl Skill {
    pub(crate) fn path(&self) -> &str {
        match self {
            Self::Path(path) | Self::Row { path, .. } => path,
        }
    }

    /// The skill has a switch of its own in the settings.
    pub(crate) fn has_setting(&self) -> bool {
        match self {
            Self::Path(_) => true,
            Self::Row { settings, .. } => *settings != Some(false),
        }
    }
}

/// The callbacks of a setting. `vis_config::SettingSpec` reads the setting itself.
#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Setting {
    pub id: String,
    read: Option<String>,
    write: Option<String>,
    on_change: Option<String>,
}

impl Setting {
    pub(crate) fn handler(&self, slot: &str) -> Option<&str> {
        let handler = match slot {
            "read" => &self.read,
            "write" => &self.write,
            "on_change" => &self.on_change,
            _ => return None,
        };
        handler.as_deref()
    }

    #[cfg(unix)]
    fn has_handler(&self) -> bool {
        self.read.is_some() || self.write.is_some() || self.on_change.is_some()
    }

    /// The extension keeps the value, and Vis asks it.
    pub(crate) fn is_external(&self) -> bool {
        self.read.is_some() && self.write.is_some()
    }
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Hook {
    pub id: String,
    /// `None` for a hook that the session runs.
    #[serde(default, deserialize_with = "operation_phase")]
    pub phase: Option<Phase>,
    #[serde(default)]
    pub ops: Vec<String>,
    #[serde(default)]
    pub is_async: bool,
}

fn operation_phase<'de, D: Deserializer<'de>>(source: D) -> Result<Option<Phase>, D::Error> {
    #[derive(Deserialize)]
    enum Declared {
        #[serde(rename = "before")]
        Before,
        #[serde(rename = "after")]
        After,
        #[serde(rename = "turn.answer/validate")]
        Answer,
        #[serde(rename = "session_provider_kickoff")]
        Kickoff,
    }
    Ok(match Declared::deserialize(source)? {
        Declared::Before => Some(Phase::Before),
        Declared::After => Some(Phase::After),
        Declared::Answer | Declared::Kickoff => None,
    })
}

/// The phases that an operation runs. The session runs the others.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::host) enum Phase {
    Before,
    After,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub(in crate::host) struct SlashCommand {
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub doc: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub usage: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub saveable: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Keybinding {
    pub key: String,
    pub handler: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct App {
    pub placement: Placement,
    pub key: String,
    pub title: String,
    pub icon: Option<String>,
    pub surfaces: Option<AppSurfaces>,
    pub roles: Option<Vec<String>>,
}

/// Which app an extension declares: one for a session, or one without a session.
/// It is a word of the declaration of a package. `AppScope` tells clients who owns an open app.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(in crate::host) enum Placement {
    Session,
    Global,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct AppAction {
    pub id: String,
}

#[derive(Clone, Debug, PartialEq, Deserialize)]
pub(in crate::host) struct Provider {
    pub id: String,
    pub label: String,
    #[serde(default, deserialize_with = "preset")]
    pub preset: Option<DeclaredPreset>,
    pub callbacks: Option<BTreeMap<String, String>>,
}

fn preset<'de, D: Deserializer<'de>>(from: D) -> Result<Option<DeclaredPreset>, D::Error> {
    let preset = Option::deserialize(from);
    preset.map_err(|error| D::Error::custom(format!("the preset of a provider: {error}")))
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
            Declaration::read(json!({"name":"demo","providers":[provider]}))
        };
        let known = json!({"base_url":"https://models.example/v1", "is_hidden":true,
            "network":{"ttft_timeout_ms":60_000}});
        let declaration = read(known).unwrap();
        let preset = declaration.providers[0].preset.as_ref().unwrap();
        assert_eq!(preset.is_hidden, Some(true));
        assert_eq!(preset.network.ttft_timeout_ms, Some(60_000));
        let error = read(json!({"base-url":"https://models.example/v1"})).unwrap_err();
        let error = error.to_string();
        assert!(
            error.contains("the preset of a provider: unknown field `base-url`"),
            "{error}"
        );
    }

    #[test]
    fn a_wrong_type_in_the_permissions_is_refused_and_grants_nothing() {
        for permissions in [
            Value::Null,
            json!([]),
            json!([[{"path":"~/data","mode":"read","reason":"Read data."}]]),
            json!({"files":{}}),
            json!({"files":[{"path":"~/data","mode":"write","reason":"Write data."}]}),
            json!({"files":[{"path":"~/data","mode":"read"}]}),
            json!({"env":"PATH"}),
            json!({"env":[1]}),
            json!({"executables":["git"]}),
            json!({"executables":{"git":{"reason":"Read history.","jail":"false"}}}),
        ] {
            let json = json!({"name":"fixture","permissions":permissions});
            assert!(Declaration::read(json).is_err(), "{permissions}");
        }
        let plain = declared(json!({"name":"fixture"}));
        assert_eq!(plain.permissions, Permissions::default());
        assert!(Declaration::read(json!(["fixture"])).is_err());
    }
}
