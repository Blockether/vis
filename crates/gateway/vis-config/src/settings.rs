//! Resolve typed setting rows without file or store access.

use crate::{Config, Tier, validate, validate_setting_value};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};

pub type Values = BTreeMap<String, Value>;
pub const SCOPES: [&str; 4] = ["global", "project", "group", "session"];

fn yes() -> bool {
    true
}
fn global() -> Vec<String> {
    vec!["global".into()]
}
fn vis() -> String {
    "vis".into()
}
fn overridable() -> String {
    "override".into()
}

/// The serializable part of a setting registration. The host owns its callbacks.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub struct SettingSpec {
    pub id: String,
    pub label: String,
    pub description: Option<String>,
    #[serde(rename = "type")]
    pub kind: String,
    pub default: Value,
    #[serde(default = "global")]
    pub scopes: Vec<String>,
    #[serde(default = "vis")]
    pub owner: String,
    #[serde(default = "overridable")]
    pub inheritance: String,
    pub group: Option<String>,
    pub parent: Option<String>,
    pub choices: Option<Vec<String>>,
    pub channels: Option<Vec<String>>,
    pub editor: Option<String>,
    pub editor_options: Option<Value>,
    #[serde(default)]
    pub is_experimental: bool,
    #[serde(default)]
    pub is_secret: bool,
    #[serde(default)]
    pub is_external: bool,
    #[serde(default = "yes")]
    pub is_settings: bool,
}

fn list(value: &Value) -> Option<Vec<String>> {
    value
        .as_array()?
        .iter()
        .map(|s| Some(s.as_str()?.to_owned()))
        .collect()
}

fn text(value: &Value, key: &str) -> Option<Option<String>> {
    crate::providers::field(value.get(key).unwrap_or(&Value::Null), |v| {
        v.as_str().map(str::to_owned)
    })
}

fn optional_list(value: &Value, key: &str) -> Option<Option<Vec<String>>> {
    crate::providers::field(value.get(key).unwrap_or(&Value::Null), list)
}

/// Built-in declarations, in registry traversal order.
pub fn builtins() -> &'static [SettingSpec] {
    #[expect(
        clippy::expect_used,
        reason = "the build embeds these declarations and the tests read them"
    )]
    static SPECS: LazyLock<Vec<SettingSpec>> = LazyLock::new(|| {
        let raw: Value = super::read_generated(include_bytes!("builtins.gen.json.zst"));
        raw.as_array()
            .expect("Setting declarations")
            .iter()
            .map(|row| SettingSpec::parse(row, None).expect("Setting declaration"))
            .map(windows_shell)
            .collect()
    });
    &SPECS
}

/// On native Windows the `bash` toggle exposes the `powershell` verb.
fn windows_shell(mut spec: SettingSpec) -> SettingSpec {
    if cfg!(windows) && spec.id == "bash" {
        spec.label = "PowerShell commands".into();
        spec.description = spec
            .description
            .map(|text| text.replace("`bash`", "`powershell`"));
    }
    spec
}

pub fn setting_id(id: &str) -> bool {
    id.as_bytes().first().is_some_and(u8::is_ascii_lowercase)
        && id.split('_').all(|segment| {
            !segment.is_empty()
                && segment
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
        })
}

impl SettingSpec {
    /// Read one row from a reviewed package. The package owns the setting;
    /// only its bound read and write callbacks can make it external.
    pub fn extension(row: &Value, owner: &str, external: bool) -> Option<Self> {
        Self::parse(row, Some((owner, external)))
    }

    fn parse(value: &Value, package: Option<(&str, bool)>) -> Option<Self> {
        let fields = value.as_object()?;
        let required = |key| fields.get(key)?.as_str().map(str::to_owned);
        let flag = |key, absent| match fields.get(key) {
            Some(v) => v.as_bool(),
            None => Some(absent),
        };
        let kind = match fields.get("type") {
            None if package.is_some() => "boolean".into(),
            _ => required("type")?,
        };
        let (owner, is_external) = match package {
            Some((owner, external)) => (owner.to_owned(), external),
            None => (
                match fields.get("owner") {
                    Some(v) => v.as_str()?.to_owned(),
                    None => vis(),
                },
                flag("is_external", false)?,
            ),
        };
        Some(Self {
            id: required("id")?,
            label: required("label")?,
            description: text(value, "description")?,
            kind,
            default: fields.get("default")?.clone(),
            scopes: match fields.get("scopes") {
                Some(v) => list(v)?,
                None => global(),
            },
            owner,
            inheritance: match fields.get("inheritance") {
                Some(v) => v.as_str()?.to_owned(),
                None => overridable(),
            },
            group: text(value, "group")?,
            parent: text(value, "parent")?,
            choices: optional_list(value, "choices")?,
            channels: optional_list(value, "channels")?,
            editor: text(value, "editor")?,
            editor_options: fields
                .get("editor_options")
                .filter(|v| !v.is_null())
                .cloned(),
            is_experimental: flag("is_experimental", false)?,
            is_secret: flag("is_secret", false)?,
            is_external,
            is_settings: flag("is_settings", true)?,
        })
    }

    pub fn allows(&self, scope: &str) -> bool {
        self.scopes.iter().any(|s| s == scope)
    }
    pub fn coerce(&self, v: &Value) -> Option<Value> {
        let token = v.as_str().map(|s| s.trim().to_ascii_lowercase());
        match self.kind.as_str() {
            "boolean" => v
                .as_bool()
                .or(match token.as_deref() {
                    Some("1" | "true" | "yes" | "on") => Some(true),
                    Some("0" | "false" | "no" | "off") => Some(false),
                    _ => None,
                })
                .map(Value::from),
            "enum" => {
                let choices = self.choices.as_deref().unwrap_or_default();
                let token = token.or_else(|| {
                    if choices.iter().any(|c| c == "fast") && choices.iter().any(|c| c == "normal")
                    {
                        v.as_bool()
                            .map(|b| (if b { "fast" } else { "normal" }).into())
                    } else {
                        None
                    }
                })?;
                choices
                    .iter()
                    .find(|c| c.eq_ignore_ascii_case(&token))
                    .map(|c| Value::from(c.clone()))
            }
            "string" => {
                let s = v
                    .as_str()
                    .map(|s| s.trim().to_owned())
                    .or_else(|| v.is_number().then(|| v.to_string()))?;
                (s.encode_utf16().count() <= 4096
                    && !s.chars().any(|c| c <= '\u{001f}' || c == '\u{007f}'))
                .then(|| Value::from(s))
            }
            "object" if self.object_problem(v).is_none() => Some(v.clone()),
            _ => None,
        }
    }

    pub fn object_problem(&self, v: &Value) -> Option<String> {
        match self.editor.as_deref() {
            Some("models") if !validate_setting_value("models_value", v) => Some(
                "Choose a preset and a mode. Custom models must have distinct provider and model pairs.".into(),
            ),
            Some("presets") => presets_problem(v),
            _ if !v.is_object() && !v.is_array() => Some("Choose a valid setting value".into()),
            _ => None,
        }
    }

    fn denial(&self, v: &Value) -> bool {
        self.inheritance == "restrict"
            && (v == false
                || (self.kind == "enum"
                    && self
                        .choices
                        .as_ref()
                        .and_then(|c| c.first())
                        .is_some_and(|c| v == c)))
    }
}

pub const SOUND_SLOTS: [&str; 3] = ["finish", "input", "error"];
pub const SOUND_BUILTINS: [&str; 5] = ["classic", "glass", "soft", "minimal", "bright"];
fn presets_problem(v: &Value) -> Option<String> {
    const INVALID: &str = "A preset needs a name of 1 to 60 characters and text for each sound.";
    let Some(presets) = v["custom"]
        .as_array()
        .filter(|_| validate_setting_value("presets_value", v))
    else {
        return Some(INVALID.into());
    };
    let mut names = BTreeSet::new();
    for preset in presets {
        let Some(name) = preset["name"].as_str() else {
            return Some(INVALID.into());
        };
        let folded = name.trim().to_lowercase();
        if SOUND_BUILTINS.contains(&folded.as_str()) {
            return Some(format!("A built-in preset is already called {name}."));
        }
        if !names.insert(folded.clone()) {
            return Some(format!("Two presets are called {folded}."));
        }
        for slot in preset["slots"]
            .as_object()
            .into_iter()
            .flat_map(serde_json::Map::keys)
        {
            if !SOUND_SLOTS.contains(&slot.as_str()) {
                return Some(format!("Preset {name} has an unknown sound: {slot}."));
            }
        }
    }
    let Some(active) = v["active"].as_str() else {
        return Some(INVALID.into());
    };
    if !SOUND_BUILTINS.contains(&active) && !presets.iter().any(|preset| preset["name"] == active) {
        return Some(format!("No preset is called {active}."));
    }
    None
}

#[derive(Clone, Copy, Debug)]
pub struct AccessField {
    pub id: &'static str,
    pub section: &'static str,
    pub key: &'static str,
    label: &'static str,
    kind: &'static str,
    editor: &'static str,
    description: Option<&'static str>,
    parent: bool,
}
macro_rules! access {
    ($id:literal, $sec:literal, $key:literal, $label:literal, $kind:literal, $editor:literal, $desc:expr, $parent:literal) => {
        AccessField {
            id: $id,
            section: $sec,
            key: $key,
            label: $label,
            kind: $kind,
            editor: $editor,
            description: $desc,
            parent: $parent,
        }
    };
}
pub const ACCESS: [AccessField; 8] = [
    access!(
        "filesystem_roots",
        "filesystem",
        "roots",
        "Filesystem roots",
        "array",
        "paths",
        Some("Folders that Vis can use besides the current project."),
        false
    ),
    access!(
        "jail_enabled",
        "jail",
        "enabled",
        "Process jail",
        "boolean",
        "switch",
        None,
        false
    ),
    access!(
        "jail_filesystem",
        "jail",
        "filesystem",
        "Filesystem access",
        "object",
        "filesystem",
        None,
        true
    ),
    access!(
        "jail_network",
        "jail",
        "network",
        "Network access",
        "object",
        "network",
        None,
        true
    ),
    access!(
        "jail_deny_exec",
        "jail",
        "deny_exec",
        "Denied executables",
        "array",
        "list",
        None,
        true
    ),
    access!(
        "jail_keychain",
        "jail",
        "keychain",
        "Keychain access",
        "boolean",
        "switch",
        None,
        true
    ),
    access!(
        "tools_allow",
        "tools",
        "allow",
        "Allowed tools",
        "array",
        "tools",
        Some(
            "Only these tools of each extension in the list stay on. Lists of wider scopes also apply."
        ),
        false
    ),
    access!(
        "tools_deny",
        "tools",
        "deny",
        "Turned-off tools",
        "array",
        "tools",
        Some("These tools are off. Lists of wider scopes also apply."),
        false
    ),
];
impl AccessField {
    pub fn store_key(self) -> String {
        format!("config:{}:{}", self.section, self.key)
    }
    fn default(self) -> Value {
        match self.kind {
            "boolean" => Value::Bool(false),
            "array" => json!([]),
            _ => json!({}),
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Layer<'a> {
    pub scope: &'a str,
    pub raw: &'a Value,
    pub stored: Option<&'a Values>,
}
/// Global files, authored project, merged project, then stored overrides.
pub fn layers<'a>(
    config: &'a Config,
    project: Option<&'a Value>,
    group: Option<&'a Values>,
    session: Option<&'a Values>,
) -> Vec<Layer<'a>> {
    let mut layers = vec![
        Layer {
            scope: "global",
            raw: config.layer(Tier::GlobalYaml),
            stored: None,
        },
        Layer {
            scope: "global",
            raw: config.layer(Tier::State),
            stored: None,
        },
    ];
    if let Some(project) = project {
        layers.extend([
            Layer {
                scope: "project",
                raw: config.layer(Tier::ProjectYaml),
                stored: None,
            },
            Layer {
                scope: "project",
                raw: project,
                stored: None,
            },
        ]);
    }
    for (scope, stored) in [("group", group), ("session", session)] {
        if let Some(stored) = stored {
            layers.push(Layer {
                scope,
                raw: &Value::Null,
                stored: Some(stored),
            });
        }
    }
    layers
}

impl<'a> Layer<'a> {
    fn toggle(&self, spec: &SettingSpec) -> Option<Value> {
        if let Some(stored) = self.stored {
            return stored.get(&spec.id).cloned();
        }
        if spec.is_external {
            return None;
        }
        let values = &self.raw["toggles"];
        let v = values
            .get(&spec.id)
            .or_else(|| (spec.id == "bash").then(|| values.get("shell")).flatten())?;
        spec.coerce(v)
    }
    fn access(&self, field: AccessField) -> Option<Value> {
        if let Some(stored) = self.stored {
            stored.get(&field.store_key()).cloned()
        } else {
            self.raw[field.section].get(field.key).cloned()
        }
    }
}

/// A single cached decision for the current six layers. Never keep file
/// contents, session IDs or secrets. A missing scope has no override.
#[derive(Debug, Default)]
pub struct ShellSwitch {
    last: Option<([Option<bool>; 6], bool)>,
}

impl ShellSwitch {
    pub fn resolve(
        &mut self,
        config: &Config,
        group: Option<&Values>,
        session: &Values,
    ) -> Option<bool> {
        let spec = builtins().iter().find(|spec| spec.id == "bash")?;
        let project = config.project_raw();
        let empty = Values::new();
        let layers = layers(
            config,
            Some(&project),
            Some(group.unwrap_or(&empty)),
            Some(session),
        );
        let mut key = [None; 6];
        for (index, layer) in layers.iter().enumerate() {
            if let Some(value) = layer.toggle(spec) {
                key[index] = Some(value.as_bool()?);
            }
        }
        if let Some((prior, enabled)) = self.last
            && prior == key
        {
            return Some(enabled);
        }
        let row = ToggleRow::resolve(spec.clone(), &layers, usize::MAX);
        let enabled = row.current().value.as_bool()?;
        self.last = Some((key, enabled));
        Some(enabled)
    }
}

/// Resolution keeps effective, own and inherited values separate.
#[derive(Clone, Debug, PartialEq)]
pub struct ResolvedValue {
    pub value: Value,
    pub source: String,
    pub own: Option<Value>,
    pub inherited: Value,
    pub inherited_source: String,
}

fn resolve<'a>(
    default: &Value,
    layers: &[Layer<'a>],
    own: usize,
    mut value_of: impl FnMut(&Layer<'a>) -> Option<Value>,
    denies: impl Fn(&Value) -> bool,
) -> ResolvedValue {
    let mut value = default.clone();
    let mut source = "default";
    let mut inherited = value.clone();
    let mut inherited_source = source;
    let mut owned = None;
    for (i, layer) in layers.iter().enumerate() {
        let picked = value_of(layer);
        if i == own {
            owned = picked.clone();
        }
        if let Some(next) = picked {
            if source == "default" || source == layer.scope || !denies(&value) {
                value = next.clone();
                source = layer.scope;
            }
            if i != own
                && (inherited_source == "default"
                    || inherited_source == layer.scope
                    || !denies(&inherited))
            {
                inherited = next;
                inherited_source = layer.scope;
            }
        }
    }
    ResolvedValue {
        value,
        source: source.into(),
        own: owned,
        inherited,
        inherited_source: inherited_source.into(),
    }
}

#[derive(Clone, Debug)]
pub struct ToggleRow {
    pub spec: SettingSpec,
    resolved: ResolvedValue,
}
impl ToggleRow {
    pub fn resolve(spec: SettingSpec, layers: &[Layer], own: usize) -> Self {
        let resolved = resolve(
            &spec.default,
            layers,
            own,
            |l| spec.allows(l.scope).then(|| l.toggle(&spec)).flatten(),
            |v| spec.denial(v),
        );
        Self { spec, resolved }
    }

    /// The project tier can merge nested authored and machine-local values.
    /// Only the local overlay supplies own values; the authored file supplies inheritance.
    pub fn resolve_project(
        spec: SettingSpec,
        effective: &[Layer],
        inherited: &[Layer],
        overlay: Layer,
    ) -> Self {
        let mut row = Self::resolve(spec, effective, usize::MAX);
        let parent = Self::resolve(row.spec.clone(), inherited, usize::MAX).resolved;
        row.resolved.inherited = parent.value;
        row.resolved.inherited_source = parent.source;
        row.resolved.own = row
            .spec
            .allows("project")
            .then(|| overlay.toggle(&row.spec))
            .flatten();
        row
    }

    pub fn current(&self) -> &ResolvedValue {
        &self.resolved
    }
    pub fn wire(&self, scope: &str) -> Value {
        let spec = &self.spec;
        let v = &self.resolved;
        let mut row = json!({"id":spec.id,"label":spec.label,"type":spec.kind,"scopes":spec.scopes,"scope":scope,"source":v.source,"is_override":v.own.is_some(),"is_experimental":spec.is_experimental,"own_value":if spec.is_secret { None } else { v.own.as_ref() }, "inherited_source":v.inherited_source, "applies":match spec.group.as_deref() { Some("skills"|"mcp"|"engines") => "next_call", Some("sounds") => "immediate", _ => "next_turn" },"editor":match spec.kind.as_str() { "boolean" => "switch", "string" if spec.is_secret => "secret", "string" => "text", "object" => spec.editor.as_deref().unwrap_or("models"), _ => "select" }});
        for (k, value) in [
            ("description", spec.description.as_ref()),
            ("parent", spec.parent.as_ref()),
        ] {
            if let Some(value) = value
                && let Some(row) = row.as_object_mut()
            {
                row.insert(k.into(), json!(value));
            }
        }
        if let Some(choices) = &spec.choices {
            row["choices"] = json!(choices);
        }
        if let Some(options) = &spec.editor_options {
            row["editor_options"] = options.clone();
        }
        if spec.inheritance == "restrict" {
            row["inheritance"] = json!(spec.inheritance);
        }
        if spec.kind == "string" {
            row["max_length"] = json!(4096);
        }
        if !spec.is_secret && !v.inherited.is_null() {
            row["inherited_value"] = v.inherited.clone();
        }
        if spec.kind == "boolean" {
            row["enabled"] = json!(v.value != false && !v.value.is_null());
        } else if spec.is_secret {
            row["is_set"] = json!(v.value.as_str().is_some_and(|s| !s.is_empty()));
        } else {
            row["value"] = v.value.clone();
        }
        row
    }

    fn revision_data(&self, scope: &str, key: &[u8; 32]) -> Value {
        let s = &self.spec;
        let v = &self.resolved;
        let digest = |v: &Value| {
            if s.is_secret {
                v.as_str()
                    .map_or_else(|| v.clone(), |text| Value::from(hmac(key, text)))
            } else {
                v.clone()
            }
        };
        let mut row = json!({"id":s.id,"label":s.label,"type":s.kind,"scopes":s.scopes,"owner":s.owner,"inheritance":s.inheritance,"is_persist":true,"is_experimental":s.is_experimental,"is_settings":s.is_settings,"default":s.default,"scope":scope,"source":v.source,"is_override":v.own.is_some(),"value":digest(&v.value),"inherited_value":digest(&v.inherited),"inherited_source":v.inherited_source,"own_value":v.own.as_ref().map(digest)});
        for (k, value) in [
            ("description", s.description.as_ref()),
            ("parent", s.parent.as_ref()),
            ("group", s.group.as_ref()),
            ("editor", s.editor.as_ref()),
        ] {
            if let Some(value) = value
                && let Some(row) = row.as_object_mut()
            {
                row.insert(k.into(), json!(value));
            }
        }
        if let Some(choices) = &s.choices {
            row["choices"] = json!(choices);
        }
        if let Some(options) = &s.editor_options {
            row["editor_options"] = options.clone();
        }
        if let Some(channels) = &s.channels {
            let mut channels = channels.clone();
            channels.sort();
            row["channels"] = json!(channels);
        }
        if s.is_secret {
            row["is_secret"] = json!(true);
        }
        row
    }
}

fn hmac(key: &[u8; 32], text: &str) -> String {
    let pad = |byte: u8| {
        let mut out = [byte; 64];
        for (byte, k) in out.iter_mut().zip(key) {
            *byte ^= k;
        }
        out
    };
    let inner = Sha256::new()
        .chain_update(pad(0x36))
        .chain_update(text)
        .finalize();
    format!(
        "{:x}",
        Sha256::new()
            .chain_update(pad(0x5c))
            .chain_update(inner)
            .finalize()
    )
}

pub fn access_row(field: AccessField, layers: &[Layer], own: usize, scope: &str) -> Value {
    let v = resolve(
        &field.default(),
        layers,
        own,
        |l| l.access(field),
        |_| false,
    );
    let mut row = json!({"id":field.id,"label":field.label,"type":field.kind,"editor":field.editor,"schema":format!("config.json#/$defs/{}/properties/{}",field.section,field.key),"scopes":SCOPES,"scope":scope,"source":v.source,"is_override":v.own.is_some(),"inherited_value":v.inherited,"inherited_source":v.inherited_source,"own_value":v.own,"applies":if field.section == "tools" {"next_call"} else {"next_turn"}});
    if let Some(d) = field
        .description
        .or((scope == "project").then_some("Project access cannot exceed host permissions."))
    {
        row["description"] = json!(d);
    }
    if field.parent {
        row["parent"] = json!("jail_enabled");
    }
    let value_key = if field.kind == "boolean" {
        "enabled"
    } else {
        "value"
    };
    if let Some(row) = row.as_object_mut() {
        row.insert(value_key.into(), v.value);
    }
    row
}

pub fn revision(
    target: &Value,
    toggles: &[ToggleRow],
    access: &[Value],
    agent: Option<&str>,
    machine: Option<&str>,
    key: &[u8; 32],
) -> String {
    let scope = target["scope"].as_str().unwrap_or_default();
    let rows = toggles
        .iter()
        .map(|r| r.revision_data(scope, key))
        .collect::<Vec<_>>();
    let input =
        json!({"target":target,"toggles":rows,"access":access,"agent":agent,"machine":machine});
    vis_codec::etag::sha256_hex(vis_codec::wire::ordered_json_str(&input).as_bytes())
}

pub fn checked_name(id: &str, value: &Value) -> Option<String> {
    let value = value.as_str()?;
    validate(&json!({id:value})).ok()?;
    Some(value.trim().to_owned())
}

pub const AGENT_ENV_LOCK: &str =
    "The environment variable VIS_AGENT_NAME sets the agent name. You cannot change it here.";
pub const AGENT_CONFIG_LOCK: &str =
    "The operator of this gateway locked the agent name. You cannot change it here.";

pub fn agent_name(config: &Config) -> Value {
    let state = config.layer(Tier::State);
    let yaml = config.layer(Tier::GlobalYaml);
    let own = state.get("agent_name");
    let inherited = yaml.get("agent_name").cloned().unwrap_or(json!("Vis"));
    let env = config
        .env("VIS_AGENT_NAME")
        .and_then(|v| checked_name("agent_name", &Value::from(v.trim())));
    let locked = state
        .get("agent_name_locked")
        .or_else(|| yaml.get("agent_name_locked"))
        == Some(&Value::Bool(true));
    let merged = config.raw();
    let raw = own
        .or_else(|| {
            if locked {
                yaml.get("agent_name")
            } else {
                merged.get("agent_name")
            }
        })
        .unwrap_or(&Value::Null);
    let name = env
        .clone()
        .or_else(|| checked_name("agent_name", raw))
        .unwrap_or_else(|| "Vis".into());
    let mut row = json!({"id":"agent_name","label":"Agent name","description":"Shared by all clients of this gateway. Overrides project names.","type":"string","value":name,"max_length":80,"editor":"text","own_value":own,"is_override":own.is_some(),"inherited_value":inherited,"inherited_source":"default","applies":"next_turn"});
    if let Some(reason) = if env.is_some() {
        Some(AGENT_ENV_LOCK)
    } else {
        locked.then_some(AGENT_CONFIG_LOCK)
    } {
        row["lock_reason"] = json!(reason);
    }
    row
}

/// The global value of a built-in setting: `state.yml`, then `config.yml`,
/// then the default. A value that the setting does not accept is skipped.
pub fn global_value(config: &Config, id: &str) -> Option<Value> {
    let spec = builtins().iter().find(|spec| spec.id == id)?;
    [Tier::State, Tier::GlobalYaml]
        .into_iter()
        .find_map(|tier| {
            config.layer(tier)["toggles"]
                .get(id)
                .and_then(|v| spec.coerce(v))
        })
        .or_else(|| Some(spec.default.clone()))
}

pub fn effective_machine_name(config: &Config) -> Option<String> {
    machine_environment(config).or_else(|| saved_machine_name(config))
}

fn saved_machine_name(config: &Config) -> Option<String> {
    config
        .layer(Tier::State)
        .get("machine_name")
        .or_else(|| config.layer(Tier::GlobalYaml).get("machine_name"))
        .and_then(|v| checked_name("machine_name", v))
}

fn machine_environment(config: &Config) -> Option<String> {
    config
        .env("VIS_MACHINE_NAME")
        .and_then(|v| checked_name("machine_name", &Value::from(v.trim())))
}

pub fn machine_name(config: &Config) -> Value {
    let saved = saved_machine_name(config);
    let env = machine_environment(config);
    let description = if env.is_some() {
        "The environment variable VIS_MACHINE_NAME sets this name now. A name that you save here applies when the variable is not set."
    } else {
        "Clients show this name for this machine. Without a name, they show the host of its address."
    };
    json!({"id":"machine_name","label":"Machine name","description":description,"type":"string","value":env.or_else(|| saved.clone()).unwrap_or_default(),"max_length":64,"editor":"text","is_optional":true,"own_value":saved,"is_override":saved.is_some(),"inherited_value":"","inherited_source":"default","applies":"immediate"})
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reviewed_rows_match_the_typed_declarations() {
        let base = json!({"id":"mode", "label":"Mode"});
        for extra in [
            json!({}),
            json!({"default":null,"choices":null,"description":null}),
            json!({"default":false,"scopes":["session"],"is_settings":false}),
            json!({"type":"enum","default":"low","choices":["low","high"]}),
            json!({"default":false,"description":42}),
            json!({"default":false,"scopes":null}),
            json!({"default":false,"channels":["stable",42]}),
            json!({"default":false,"is_secret":null}),
            json!({"default":false,"inheritance":null}),
            json!({"default":false,"type":null}),
            json!({"default":false,"owner":false,"is_external":null}),
        ] {
            let mut row = base.clone();
            row.as_object_mut()
                .unwrap()
                .extend(extra.as_object().unwrap().clone());
            let mut old = row.as_object().unwrap().clone();
            old.entry("type").or_insert_with(|| "boolean".into());
            old.insert("owner".into(), "fixture".into());
            old.insert("is_external".into(), true.into());
            let expected = serde_json::from_value::<SettingSpec>(Value::Object(old)).ok();
            assert_eq!(
                SettingSpec::extension(&row, "fixture", true),
                expected,
                "{row}"
            );
        }
    }

    #[test]
    fn priority_settings_share_the_wire_contract() {
        let fixture: Value = serde_json::from_str(include_str!(
            "../../../../contract/fixtures/setting-models.json"
        ))
        .unwrap();
        for entry in ["row", "write", "clear_write"] {
            assert!(validate_setting_value(
                "models_value",
                &fixture[entry]["value"]
            ));
        }
        for bad in fixture["invalid_values"].as_array().unwrap() {
            assert!(
                !validate_setting_value("models_value", &bad["value"]),
                "{bad}"
            );
        }
    }

    #[test]
    fn packed_catalog_matches_the_original_declarations() {
        let typed: Vec<SettingSpec> = serde_json::from_str(include_str!("builtins.json")).unwrap();
        assert_eq!(builtins(), typed);
    }
}
