//! Resolve typed setting rows without file or store access.

use crate::{Config, Tier, validate, validate_setting_value};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_contract::{
    nullable::Nullable,
    settings::{
        PresetsOptions, Setting, SettingApplies, SettingEditor, SettingInheritance, SettingScope,
        SettingSource, SettingType, SoundPresets,
    },
};

pub type Values = BTreeMap<String, Value>;
pub const SCOPES: [SettingScope; 3] = [
    SettingScope::Global,
    SettingScope::Project,
    SettingScope::Session,
];

fn yes() -> bool {
    true
}
fn global() -> Vec<SettingScope> {
    vec![SettingScope::Global]
}
fn vis() -> String {
    "vis".into()
}
const fn overridable() -> SettingInheritance {
    SettingInheritance::Override
}

/// The serializable part of a setting registration. The host owns its callbacks.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub struct SettingSpec {
    pub id: String,
    pub label: String,
    pub description: Option<String>,
    #[serde(rename = "type")]
    pub kind: SettingType,
    pub default: Value,
    #[serde(default = "global")]
    pub scopes: Vec<SettingScope>,
    #[serde(default = "vis")]
    pub owner: String,
    #[serde(default = "overridable")]
    pub inheritance: SettingInheritance,
    pub group: Option<String>,
    pub parent: Option<String>,
    pub choices: Option<Vec<String>>,
    pub channels: Option<Vec<String>>,
    pub editor: Option<SettingEditor>,
    pub editor_options: Option<PresetsOptions>,
    #[serde(default)]
    pub is_experimental: bool,
    #[serde(default)]
    pub is_secret: bool,
    #[serde(default)]
    pub is_external: bool,
    #[serde(default = "yes")]
    pub is_settings: bool,
}

/// Built-in declarations, in registry traversal order.
pub fn builtins() -> &'static [SettingSpec] {
    static SPECS: LazyLock<Vec<SettingSpec>> = LazyLock::new(|| {
        let specs: Vec<SettingSpec> =
            super::read_generated(include_bytes!("builtins.gen.json.zst"));
        specs.into_iter().map(windows_shell).collect()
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
        let mut fields = row.as_object()?.clone();
        fields.entry("type").or_insert_with(|| "boolean".into());
        fields.insert("owner".into(), owner.into());
        fields.insert("is_external".into(), external.into());
        serde_json::from_value(Value::Object(fields)).ok()
    }

    pub fn allows(&self, scope: SettingScope) -> bool {
        self.scopes.contains(&scope)
    }
    pub fn coerce(&self, v: &Value) -> Option<Value> {
        let token = v.as_str().map(|s| s.trim().to_ascii_lowercase());
        match self.kind {
            SettingType::Boolean => v
                .as_bool()
                .or(match token.as_deref() {
                    Some("1" | "true" | "yes" | "on") => Some(true),
                    Some("0" | "false" | "no" | "off") => Some(false),
                    _ => None,
                })
                .map(Value::from),
            SettingType::Enum => {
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
            SettingType::String => {
                let s = v
                    .as_str()
                    .map(|s| s.trim().to_owned())
                    .or_else(|| v.is_number().then(|| v.to_string()))?;
                (s.encode_utf16().count() <= 4096
                    && !s.chars().any(|c| c <= '\u{001f}' || c == '\u{007f}'))
                .then(|| Value::from(s))
            }
            SettingType::Object => self.object_problem(v).is_none().then(|| v.clone()),
            // No declaration can have these types.
            SettingType::Number | SettingType::Array => None,
        }
    }

    pub fn object_problem(&self, v: &Value) -> Option<String> {
        match self.editor {
            Some(SettingEditor::Models) if !validate_setting_value("models_value", v) => Some(
                "Choose a preset and a mode. Custom models must have distinct provider and model pairs.".into(),
            ),
            Some(SettingEditor::Presets) => presets_problem(v),
            _ if !v.is_object() && !v.is_array() => Some("Choose a valid setting value".into()),
            _ => None,
        }
    }

    fn denial(&self, v: &Value) -> bool {
        self.inheritance == SettingInheritance::Restrict
            && (v == false
                || (self.kind == SettingType::Enum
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
    let presets = SoundPresets::deserialize(v)
        .ok()
        .filter(|_| validate_setting_value("presets_value", v));
    let Some(SoundPresets { active, custom }) = presets else {
        return Some(INVALID.into());
    };
    let mut names = BTreeSet::new();
    for preset in &custom {
        let name = &preset.name;
        let folded = name.trim().to_lowercase();
        if SOUND_BUILTINS.contains(&folded.as_str()) {
            return Some(format!("A built-in preset is already called {name}."));
        }
        if let Some(folded) = names.replace(folded) {
            return Some(format!("Two presets are called {folded}."));
        }
        if let Some(slot) = preset
            .slots
            .keys()
            .find(|slot| !SOUND_SLOTS.contains(&slot.as_str()))
        {
            return Some(format!("Preset {name} has an unknown sound: {slot}."));
        }
    }
    let is_known = SOUND_BUILTINS.contains(&active.as_str())
        || custom.iter().any(|preset| preset.name == active);
    (!is_known).then(|| format!("No preset is called {active}."))
}

#[derive(Clone, Copy, Debug)]
pub struct AccessField {
    pub id: &'static str,
    pub section: &'static str,
    pub key: &'static str,
    label: &'static str,
    kind: SettingType,
    editor: SettingEditor,
    description: Option<&'static str>,
    parent: bool,
}
macro_rules! access {
    ($id:literal, $sec:literal, $key:literal, $label:literal, $kind:ident, $editor:ident, $desc:expr, $parent:literal) => {
        AccessField {
            id: $id,
            section: $sec,
            key: $key,
            label: $label,
            kind: SettingType::$kind,
            editor: SettingEditor::$editor,
            description: $desc,
            parent: $parent,
        }
    };
}
pub const ACCESS: [AccessField; 6] = [
    access!(
        "filesystem_roots",
        "filesystem",
        "roots",
        "Filesystem roots",
        Array,
        Paths,
        Some("Folders that Vis can use besides the current project."),
        false
    ),
    access!(
        "jail_enabled",
        "jail",
        "enabled",
        "Process jail",
        Boolean,
        Switch,
        None,
        false
    ),
    access!(
        "jail_filesystem",
        "jail",
        "filesystem",
        "Filesystem access",
        Object,
        Filesystem,
        None,
        true
    ),
    access!(
        "jail_network",
        "jail",
        "network",
        "Network access",
        Object,
        Network,
        None,
        true
    ),
    access!(
        "jail_deny_exec",
        "jail",
        "deny_exec",
        "Denied executables",
        Array,
        List,
        None,
        true
    ),
    access!(
        "jail_keychain",
        "jail",
        "keychain",
        "Keychain access",
        Boolean,
        Switch,
        None,
        true
    ),
];
impl AccessField {
    pub fn store_key(self) -> String {
        format!("config:{}:{}", self.section, self.key)
    }
    fn default(self) -> Value {
        match self.kind {
            SettingType::Boolean => Value::Bool(false),
            SettingType::Array => json!([]),
            SettingType::Enum | SettingType::Number | SettingType::Object | SettingType::String => {
                json!({})
            }
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct Layer<'a> {
    pub scope: SettingScope,
    pub raw: &'a Value,
    pub stored: Option<&'a Values>,
}
/// Global files, authored project, merged project, then stored overrides.
pub fn layers<'a>(
    config: &'a Config,
    project: Option<&'a Value>,
    session: Option<&'a Values>,
) -> Vec<Layer<'a>> {
    let mut layers = vec![
        Layer {
            scope: SettingScope::Global,
            raw: config.layer(Tier::GlobalYaml),
            stored: None,
        },
        Layer {
            scope: SettingScope::Global,
            raw: config.layer(Tier::State),
            stored: None,
        },
    ];
    if let Some(project) = project {
        layers.extend([
            Layer {
                scope: SettingScope::Project,
                raw: config.layer(Tier::ProjectYaml),
                stored: None,
            },
            Layer {
                scope: SettingScope::Project,
                raw: project,
                stored: None,
            },
        ]);
    }
    if let Some(stored) = session {
        layers.push(Layer {
            scope: SettingScope::Session,
            raw: &Value::Null,
            stored: Some(stored),
        });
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
        let values = super::files::toggles(self.raw)?;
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
    last: Option<([Option<bool>; 5], bool)>,
}

impl ShellSwitch {
    pub fn resolve(&mut self, config: &Config, session: &Values) -> Option<bool> {
        let spec = builtins().iter().find(|spec| spec.id == "bash")?;
        let project = config.project_raw();
        let layers = layers(config, Some(&project), Some(session));
        let mut key = [None; 5];
        for (slot, layer) in key.iter_mut().zip(&layers) {
            if let Some(value) = layer.toggle(spec) {
                *slot = Some(value.as_bool()?);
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
    pub source: SettingSource,
    pub own: Option<Value>,
    pub inherited: Value,
    pub inherited_source: SettingSource,
}

fn resolve<'a>(
    default: &Value,
    layers: &[Layer<'a>],
    own: usize,
    mut value_of: impl FnMut(&Layer<'a>) -> Option<Value>,
    denies: impl Fn(&Value) -> bool,
) -> ResolvedValue {
    let mut value = default.clone();
    let mut source = SettingSource::Default;
    let mut inherited = value.clone();
    let mut inherited_source = source;
    let mut owned = None;
    for (i, layer) in layers.iter().enumerate() {
        let picked = value_of(layer);
        if i == own {
            owned = picked.clone();
        }
        if let Some(next) = picked {
            let scope = layer.scope.into();
            let is_open = |source| source == SettingSource::Default || source == scope;
            if is_open(source) || !denies(&value) {
                value = next.clone();
                source = scope;
            }
            if i != own && (is_open(inherited_source) || !denies(&inherited)) {
                inherited = next;
                inherited_source = scope;
            }
        }
    }
    ResolvedValue {
        value,
        source,
        own: owned,
        inherited,
        inherited_source,
    }
}

impl ResolvedValue {
    pub fn is_on(&self) -> bool {
        self.value != false && !self.value.is_null()
    }

    /// The fields that a value gives to each row.
    fn wire(&self, id: &str, label: &str, kind: SettingType, scope: SettingScope) -> Setting {
        Setting {
            scope: Some(scope),
            source: Some(self.source),
            is_override: Some(self.own.is_some()),
            own_value: self.own.clone().into(),
            inherited_source: Some(self.inherited_source),
            ..Setting::new(id.into(), label.into(), kind)
        }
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
            .allows(SettingScope::Project)
            .then(|| overlay.toggle(&row.spec))
            .flatten();
        row
    }

    pub fn current(&self) -> &ResolvedValue {
        &self.resolved
    }
    pub fn wire(&self, scope: SettingScope) -> Setting {
        let spec = &self.spec;
        let v = &self.resolved;
        let mut row = v.wire(&spec.id, &spec.label, spec.kind, scope);
        row.description.clone_from(&spec.description);
        row.scopes = Some(spec.scopes.clone());
        row.is_experimental = Some(spec.is_experimental);
        row.applies = Some(match spec.group.as_deref() {
            Some("skills" | "mcp" | "engines") => SettingApplies::NextCall,
            Some("sounds") => SettingApplies::Immediate,
            _ => SettingApplies::NextTurn,
        });
        row.editor = Some(match spec.kind {
            SettingType::Boolean => SettingEditor::Switch,
            SettingType::String if spec.is_secret => SettingEditor::Secret,
            SettingType::String => SettingEditor::Text,
            SettingType::Object => spec.editor.unwrap_or(SettingEditor::Models),
            SettingType::Enum | SettingType::Number | SettingType::Array => SettingEditor::Select,
        });
        row.parent.clone_from(&spec.parent);
        row.choices.clone_from(&spec.choices);
        row.editor_options.clone_from(&spec.editor_options);
        row.inheritance = Some(spec.inheritance).filter(|v| *v == SettingInheritance::Restrict);
        row.max_length = (spec.kind == SettingType::String).then_some(4096);
        if spec.is_secret {
            row.own_value = Nullable::Null;
        } else if !v.inherited.is_null() {
            row.inherited_value = Nullable::Value(v.inherited.clone());
        }
        if spec.kind == SettingType::Boolean {
            row.enabled = Some(v.is_on());
        } else if spec.is_secret {
            row.is_set = Some(v.value.as_str().is_some_and(|s| !s.is_empty()));
        } else {
            row.value = Nullable::Value(v.value.clone());
        }
        row
    }

    fn revision_data(&self, scope: SettingScope, key: &[u8; 32]) -> HashedToggle<'_> {
        let s = &self.spec;
        let v = &self.resolved;
        let digest = |value: &Value| match value.as_str() {
            Some(text) if s.is_secret => {
                vis_codec::etag::hmac_sha256_hex(key, &[text.as_bytes()]).into()
            }
            _ => value.clone(),
        };
        let mut channels = s.channels.clone();
        if let Some(channels) = &mut channels {
            channels.sort();
        }
        HashedToggle {
            id: &s.id,
            label: &s.label,
            kind: s.kind,
            scopes: &s.scopes,
            owner: &s.owner,
            inheritance: s.inheritance,
            is_persist: true,
            is_experimental: s.is_experimental,
            is_settings: s.is_settings,
            default: &s.default,
            scope,
            source: v.source,
            is_override: v.own.is_some(),
            value: digest(&v.value),
            inherited_value: digest(&v.inherited),
            inherited_source: v.inherited_source,
            own_value: v.own.as_ref().map(digest),
            description: s.description.as_deref(),
            parent: s.parent.as_deref(),
            group: s.group.as_deref(),
            editor: s.editor,
            choices: s.choices.as_deref(),
            editor_options: s.editor_options.as_ref(),
            channels,
            is_secret: s.is_secret,
        }
    }
}

/// The resolved value of one access field.
#[derive(Clone, Debug)]
pub struct AccessRow {
    pub field: AccessField,
    resolved: ResolvedValue,
}

impl AccessRow {
    pub fn resolve(field: AccessField, layers: &[Layer], own: usize) -> Self {
        let default = field.default();
        let resolved = resolve(&default, layers, own, |l| l.access(field), |_| false);
        Self { field, resolved }
    }

    /// The merged project definitions supply the effective value. The separate overlay is the
    /// only project tier that supplies an own value.
    #[must_use]
    pub fn with_overlay(mut self, overlay: Layer) -> Self {
        self.resolved.own = overlay.access(self.field).filter(|value| !value.is_null());
        self
    }

    pub const fn current(&self) -> &ResolvedValue {
        &self.resolved
    }

    pub fn wire(&self, scope: SettingScope) -> Setting {
        let field = self.field;
        let v = &self.resolved;
        let mut row = v.wire(field.id, field.label, field.kind, scope);
        let bound = "Project access cannot exceed host permissions.";
        let bound = (scope == SettingScope::Project).then_some(bound);
        row.description = field.description.or(bound).map(str::to_owned);
        row.scopes = Some(SCOPES.into());
        row.editor = Some(field.editor);
        let schema = format!(
            "config.json#/$defs/{}/properties/{}",
            field.section, field.key
        );
        row.schema = Some(schema);
        row.applies = Some(SettingApplies::NextTurn);
        row.inherited_value = Nullable::Value(v.inherited.clone());
        row.parent = field.parent.then(|| "jail_enabled".into());
        if field.kind == SettingType::Boolean {
            row.enabled = Some(v.is_on());
        } else {
            row.value = Nullable::Value(v.value.clone());
        }
        row
    }
}

/// Whose settings a revision is about.
#[derive(Clone, Copy, Debug, Serialize)]
pub struct RevisionTarget<'a> {
    pub scope: SettingScope,
    pub target_id: Option<&'a str>,
    pub label: &'a str,
    pub root: Option<&'a str>,
    pub project_id: Option<&'a str>,
}

/// A toggle in the hash of a revision. The field order is a part of the hash.
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is a field of the hash"
)]
#[derive(Serialize)]
struct HashedToggle<'a> {
    id: &'a str,
    label: &'a str,
    #[serde(rename = "type")]
    kind: SettingType,
    scopes: &'a [SettingScope],
    owner: &'a str,
    inheritance: SettingInheritance,
    is_persist: bool,
    is_experimental: bool,
    is_settings: bool,
    default: &'a Value,
    scope: SettingScope,
    source: SettingSource,
    is_override: bool,
    /// A secret text is a keyed digest here.
    value: Value,
    inherited_value: Value,
    inherited_source: SettingSource,
    own_value: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    parent: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    group: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    editor: Option<SettingEditor>,
    #[serde(skip_serializing_if = "Option::is_none")]
    choices: Option<&'a [String]>,
    #[serde(skip_serializing_if = "Option::is_none")]
    editor_options: Option<&'a PresetsOptions>,
    #[serde(skip_serializing_if = "Option::is_none")]
    channels: Option<Vec<String>>,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    is_secret: bool,
}

/// What the hash of a revision covers.
#[derive(Serialize)]
struct Hashed<'a> {
    target: RevisionTarget<'a>,
    toggles: Vec<HashedToggle<'a>>,
    access: Vec<Setting>,
    agent: Option<&'a str>,
    machine: Option<&'a str>,
}

/// What a revision covers.
#[derive(Clone, Copy, Debug)]
pub struct RevisionInput<'a> {
    pub scope: SettingScope,
    pub target: RevisionTarget<'a>,
    pub toggles: &'a [ToggleRow],
    pub access: &'a [AccessRow],
    pub agent: Option<&'a str>,
    pub machine: Option<&'a str>,
}

pub fn revision(input: RevisionInput<'_>, key: &[u8; 32]) -> String {
    let RevisionInput { scope, agent, .. } = input;
    let toggles = input.toggles.iter().map(|r| r.revision_data(scope, key));
    let access = input.access.iter().map(|r| r.wire(scope));
    let input = json!(Hashed {
        target: input.target,
        toggles: toggles.collect(),
        access: access.collect(),
        agent,
        machine: input.machine,
    });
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

pub fn agent_name(config: &Config) -> Setting {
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
    let lock = if env.is_some() {
        Some(AGENT_ENV_LOCK)
    } else {
        locked.then_some(AGENT_CONFIG_LOCK)
    };
    let own = own.cloned();
    Setting {
        description: Some("Shared by all clients of this gateway. Overrides project names.".into()),
        value: Nullable::Value(name.into()),
        max_length: Some(80),
        editor: Some(SettingEditor::Text),
        is_override: Some(own.is_some()),
        own_value: own.into(),
        inherited_value: Nullable::Value(inherited),
        inherited_source: Some(SettingSource::Default),
        applies: Some(SettingApplies::NextTurn),
        lock_reason: lock.map(str::to_owned),
        ..Setting::new(
            "agent_name".into(),
            "Agent name".into(),
            SettingType::String,
        )
    }
}

/// The global value of a built-in setting: `state.yml`, then `config.yml`,
/// then the default. A value that the setting does not accept is skipped.
pub fn global_value(config: &Config, id: &str) -> Option<Value> {
    let spec = builtins().iter().find(|spec| spec.id == id)?;
    [Tier::State, Tier::GlobalYaml]
        .into_iter()
        .find_map(|tier| {
            let value = super::files::toggles(config.layer(tier))?.get(id)?;
            spec.coerce(value)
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

pub fn machine_name(config: &Config) -> Setting {
    let saved = saved_machine_name(config);
    let env = machine_environment(config);
    let description = if env.is_some() {
        "The environment variable VIS_MACHINE_NAME sets this name now. A name that you save here applies when the variable is not set."
    } else {
        "Clients show this name for this machine. Without a name, they show the host of its address."
    };
    let name = env.or_else(|| saved.clone()).unwrap_or_default();
    Setting {
        description: Some(description.into()),
        value: Nullable::Value(name.into()),
        max_length: Some(64),
        editor: Some(SettingEditor::Text),
        is_optional: Some(true),
        is_override: Some(saved.is_some()),
        own_value: saved.map(Value::from).into(),
        inherited_value: Nullable::Value("".into()),
        inherited_source: Some(SettingSource::Default),
        applies: Some(SettingApplies::Immediate),
        ..Setting::new(
            "machine_name".into(),
            "Machine name".into(),
            SettingType::String,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_text_of_a_revision_keeps_its_bytes() {
        let text = |spec: Value, own: Option<Value>| {
            let spec = SettingSpec::extension(&spec, "fixture", false).unwrap();
            let resolved = ResolvedValue {
                value: own.clone().unwrap_or_else(|| spec.default.clone()),
                source: SettingSource::Global,
                own,
                inherited: spec.default.clone(),
                inherited_source: SettingSource::Default,
            };
            let row = ToggleRow { spec, resolved };
            json!(row.revision_data(SettingScope::Session, &[7; 32])).to_string()
        };
        assert_eq!(
            text(json!({"id":"a","label":"A","default":false}), None),
            concat!(
                r#"{"id":"a","label":"A","type":"boolean","scopes":["global"],"owner":"fixture","#,
                r#""inheritance":"override","is_persist":true,"is_experimental":false,"#,
                r#""is_settings":true,"default":false,"scope":"session","source":"global","#,
                r#""is_override":false,"value":false,"inherited_value":false,"#,
                r#""inherited_source":"default","own_value":null}"#
            )
        );
        let secret = json!({"id":"b","label":"B","type":"string","default":"x","is_secret":true,
            "description":"D","parent":"a","group":"g","editor":"presets",
            "choices":["x","y"],"channels":["stable","beta"],"editor_options":
            {"slots":[{"id":"finish","label":"Finish"}],"builtin":[]}});
        assert_eq!(
            text(secret, Some(json!("y"))),
            concat!(
                r#"{"id":"b","label":"B","type":"string","scopes":["global"],"owner":"fixture","#,
                r#""inheritance":"override","is_persist":true,"is_experimental":false,"#,
                r#""is_settings":true,"default":"x","scope":"session","source":"global","#,
                r#""is_override":true,"value":"#,
                r#""35af49c403c756bc8ba08a2b9e690844739b6043961bd14f3b5ffe811bafa603","#,
                r#""inherited_value":"#,
                r#""5b29e7ebdee0465c31c16b2fca787e1588ec74bd4c3e9f479103b2392c677d06","#,
                r#""inherited_source":"default","own_value":"#,
                r#""35af49c403c756bc8ba08a2b9e690844739b6043961bd14f3b5ffe811bafa603","#,
                r#""description":"D","parent":"a","group":"g","editor":"presets","#,
                r#""choices":["x","y"],"editor_options":{"slots":[{"id":"finish","#,
                r#""label":"Finish"}],"builtin":[]},"channels":["beta","stable"],"#,
                r#""is_secret":true}"#
            )
        );
    }

    #[test]
    fn a_package_row_that_the_contract_refuses_is_no_setting() {
        for (extra, is_setting) in [
            (json!({}), false),
            (
                json!({"default":null,"choices":null,"description":null}),
                true,
            ),
            (
                json!({"default":false,"scopes":["session"],"is_settings":false}),
                true,
            ),
            (
                json!({"type":"enum","default":"low","choices":["low","high"]}),
                true,
            ),
            // The gateway sets these two keys itself.
            (
                json!({"default":false,"owner":false,"is_external":null}),
                true,
            ),
            (json!({"default":false,"description":42}), false),
            (json!({"default":false,"scopes":null}), false),
            (json!({"default":false,"scopes":["machine"]}), false),
            (json!({"default":false,"channels":["stable",42]}), false),
            (json!({"default":false,"is_secret":null}), false),
            (json!({"default":false,"inheritance":null}), false),
            (json!({"default":false,"type":null}), false),
            (
                json!({"default":{},"type":"object","editor":"color"}),
                false,
            ),
            (
                json!({"default":{},"type":"object","editor":"presets","editor_options":
                    {"slots":[{"id":"finish","label":"Finish"}],"builtin":[]}}),
                true,
            ),
            (
                json!({"default":{},"type":"object","editor":"presets","editor_options":
                    {"slots":[{"id":"finish"}],"builtin":[]}}),
                false,
            ),
        ] {
            let mut row = json!({"id":"mode", "label":"Mode"});
            let fields = row.as_object_mut().unwrap();
            fields.extend(extra.as_object().unwrap().clone());
            let spec = SettingSpec::extension(&row, "fixture", true);
            assert_eq!(spec.is_some(), is_setting, "{row}");
            assert!(spec.is_none_or(|spec| spec.owner == "fixture" && spec.is_external));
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
}
