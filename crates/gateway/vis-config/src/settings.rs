//! Resolve typed setting rows without file or store access.

use crate::{
    Config, Tier,
    document::{self, Key},
    validate_at, validate_setting_value,
};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    sync::LazyLock,
};
use vis_codec::wire::{Ordered, canonical_json_str};
use vis_contract::{
    env::Var,
    foreign,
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
/// A package cannot name another owner, so its word has no meaning.
fn owner<'de, D: Deserializer<'de>>(from: D) -> Result<String, D::Error> {
    Ok(foreign::string(from)?.unwrap_or_else(vis))
}
const fn boolean() -> SettingType {
    SettingType::Boolean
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
    #[serde(rename = "type", default = "boolean")]
    pub kind: SettingType,
    pub default: Value,
    #[serde(default = "global")]
    pub scopes: Vec<SettingScope>,
    #[serde(default = "vis", deserialize_with = "owner")]
    pub owner: String,
    #[serde(default = "overridable")]
    pub inheritance: SettingInheritance,
    /// A row does not say it. Only Vis gives its own settings a place on the settings page.
    #[serde(skip_deserializing)]
    pub group: Option<SettingGroup>,
    pub parent: Option<String>,
    pub choices: Option<Vec<String>>,
    pub channels: Option<Vec<String>>,
    pub editor: Option<SettingEditor>,
    pub editor_options: Option<PresetsOptions>,
    #[serde(default)]
    pub is_experimental: bool,
    #[serde(default)]
    pub is_secret: bool,
    /// A row does not say it. The host knows which settings a package keeps itself.
    #[serde(skip_deserializing)]
    pub is_external: bool,
    #[serde(default = "yes")]
    pub is_settings: bool,
}

include!("builtins_gen.rs");

vis_contract::vocabulary! {
    /// The place of a setting of Vis on the settings page.
    SettingGroup {
        Apps => "apps",
        Engines => "engines",
        Provider => "provider",
        Sandbox => "sandbox",
        Session => "session",
        Skills => "skills",
        Sounds => "sounds",
        Voice => "voice",
    }
}

impl BuiltIn {
    pub fn spec(self) -> &'static SettingSpec {
        let is_own = |spec: &&SettingSpec| spec.id == self.wire();
        #[expect(clippy::expect_used, reason = "both come from builtins.json")]
        builtins()
            .iter()
            .find(is_own)
            .expect("each built-in setting has a declaration")
    }
}

/// A setting in `builtins.json`, with its place on the settings page.
#[derive(Deserialize)]
struct BuiltInRow {
    group: Option<SettingGroup>,
    #[serde(flatten)]
    spec: SettingSpec,
}

/// Built-in declarations, in registry traversal order.
pub fn builtins() -> &'static [SettingSpec] {
    static SPECS: LazyLock<Vec<SettingSpec>> = LazyLock::new(|| {
        let rows: Vec<BuiltInRow> = super::read_generated(include_bytes!("builtins.gen.json.zst"));
        rows.into_iter()
            .map(|BuiltInRow { group, spec }| windows_shell(SettingSpec { group, ..spec }))
            .collect()
    });
    &SPECS
}

/// On native Windows the `bash` toggle exposes the `powershell` verb.
fn windows_shell(mut spec: SettingSpec) -> SettingSpec {
    if cfg!(windows) && spec.built_in() == Some(BuiltIn::Bash) {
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
    /// The setting of Vis with this ID. `None` for one of an extension.
    pub fn built_in(&self) -> Option<BuiltIn> {
        BuiltIn::from_wire(&self.id)
    }

    /// Read one row from a reviewed package. The package owns the setting;
    /// only its bound read and write callbacks can make it external.
    pub fn extension(row: &Value, owner: &str, external: bool) -> serde_json::Result<Self> {
        let spec = Self::deserialize(row)?;
        Ok(Self {
            owner: owner.into(),
            is_external: external,
            ..spec
        })
    }

    pub fn allows(&self, scope: SettingScope) -> bool {
        self.scopes.contains(&scope)
    }
    /// The value that this setting takes from `v`, or nothing when it does not accept `v`.
    pub fn coerce<'v>(&self, v: &'v Value) -> Option<Cow<'v, Value>> {
        let token = v.as_str().map(str::trim);
        match self.kind {
            SettingType::Boolean => {
                let is_one_of = |words: [&str; 4]| {
                    token.is_some_and(|t| words.iter().any(|word| t.eq_ignore_ascii_case(word)))
                };
                let is_on = v.as_bool().or_else(|| {
                    is_one_of(["1", "true", "yes", "on"])
                        .then_some(true)
                        .or_else(|| is_one_of(["0", "false", "no", "off"]).then_some(false))
                });
                is_on.map(|is_on| Cow::Owned(is_on.into()))
            }
            SettingType::Enum => {
                let choices = self.choices.as_deref().unwrap_or_default();
                let has = |choice: &str| choices.iter().any(|c| c == choice);
                let token = token.or_else(|| {
                    let is_fast = v.as_bool().filter(|_| has("fast") && has("normal"))?;
                    Some(if is_fast { "fast" } else { "normal" })
                })?;
                let choice = choices.iter().find(|c| c.eq_ignore_ascii_case(token))?;
                Some(Cow::Owned(choice.as_str().into()))
            }
            SettingType::String => {
                let s = token
                    .map(str::to_owned)
                    .or_else(|| v.is_number().then(|| v.to_string()))?;
                (s.encode_utf16().count() <= 4096
                    && !s.chars().any(|c| c <= '\u{001f}' || c == '\u{007f}'))
                .then(|| Cow::Owned(s.into()))
            }
            SettingType::Object => self.object_problem(v).is_none().then_some(Cow::Borrowed(v)),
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
    pub section: Key,
    pub key: Key,
    label: &'static str,
    kind: SettingType,
    editor: SettingEditor,
    description: Option<&'static str>,
    parent: bool,
}
macro_rules! access {
    ($id:literal, $sec:ident, $key:ident, $label:literal, $kind:ident, $editor:ident, $desc:expr, $parent:literal) => {
        AccessField {
            id: $id,
            section: Key::$sec,
            key: Key::$key,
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
        Filesystem,
        Roots,
        "Filesystem roots",
        Array,
        Paths,
        Some("Folders that Vis can use besides the current project."),
        false
    ),
    access!(
        "jail_enabled",
        Jail,
        Enabled,
        "Process jail",
        Boolean,
        Switch,
        None,
        false
    ),
    access!(
        "jail_filesystem",
        Jail,
        Filesystem,
        "Filesystem access",
        Object,
        Filesystem,
        None,
        true
    ),
    access!(
        "jail_network",
        Jail,
        Network,
        "Network access",
        Object,
        Network,
        None,
        true
    ),
    access!(
        "jail_deny_exec",
        Jail,
        DenyExec,
        "Denied executables",
        Array,
        List,
        None,
        true
    ),
    access!(
        "jail_keychain",
        Jail,
        Keychain,
        "Keychain access",
        Boolean,
        Switch,
        None,
        true
    ),
];
impl AccessField {
    pub fn store_key(self) -> String {
        format!("config:{}:{}", self.section.wire(), self.key.wire())
    }
    fn default(self) -> Value {
        match self.kind {
            SettingType::Boolean => Value::Bool(false),
            SettingType::Array => Value::Array(Vec::new()),
            SettingType::Enum | SettingType::Number | SettingType::Object | SettingType::String => {
                Value::Object(Map::new())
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
    fn toggle(&self, spec: &SettingSpec) -> Option<Cow<'a, Value>> {
        if let Some(stored) = self.stored {
            return stored.get(&spec.id).map(Cow::Borrowed);
        }
        if spec.is_external {
            return None;
        }
        let values = super::files::toggles(self.raw)?;
        spec.coerce(values.get(&spec.id)?)
    }
    fn access(&self, field: AccessField) -> Option<Cow<'a, Value>> {
        let value = self.stored.map_or_else(
            || document::get(self.raw, &[field.section.into(), field.key.into()]),
            |stored| stored.get(&field.store_key()),
        );
        value.map(Cow::Borrowed)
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
        let spec = BuiltIn::Bash.spec();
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
        let row = ToggleRow::resolve(Cow::Borrowed(spec), &layers, usize::MAX);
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
    default: &'a Value,
    layers: &[Layer<'a>],
    own: usize,
    mut value_of: impl FnMut(&Layer<'a>) -> Option<Cow<'a, Value>>,
    denies: impl Fn(&Value) -> bool,
) -> ResolvedValue {
    let mut value = Cow::Borrowed(default);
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
        value: value.into_owned(),
        source,
        own: owned.map(Cow::into_owned),
        inherited: inherited.into_owned(),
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
    pub spec: Cow<'static, SettingSpec>,
    resolved: ResolvedValue,
}
impl ToggleRow {
    pub fn resolve(spec: Cow<'static, SettingSpec>, layers: &[Layer], own: usize) -> Self {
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
        spec: Cow<'static, SettingSpec>,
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
            .flatten()
            .map(Cow::into_owned);
        row
    }

    pub fn current(&self) -> &ResolvedValue {
        &self.resolved
    }
    pub fn into_value(self) -> Value {
        self.resolved.value
    }
    pub fn wire(&self, scope: SettingScope) -> Setting {
        let spec = &self.spec;
        let v = &self.resolved;
        let mut row = v.wire(&spec.id, &spec.label, spec.kind, scope);
        row.description.clone_from(&spec.description);
        row.scopes = Some(spec.scopes.clone());
        row.is_experimental = Some(spec.is_experimental);
        row.applies = Some(match spec.group {
            Some(SettingGroup::Skills | SettingGroup::Engines) => SettingApplies::NextCall,
            Some(SettingGroup::Sounds) => SettingApplies::Immediate,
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
        let s = &*self.spec;
        let v = &self.resolved;
        let hashed = |value| Hashable::new(value, s.is_secret, key);
        let channels = s.channels.as_ref().map(|channels| {
            let mut channels: Vec<_> = channels.iter().map(String::as_str).collect();
            channels.sort_unstable();
            channels
        });
        HashedToggle {
            channels,
            choices: s.choices.as_deref(),
            default: Ordered(&s.default),
            description: s.description.as_deref(),
            editor: s.editor,
            editor_options: s.editor_options.as_ref().map(sorted),
            group: s.group,
            id: &s.id,
            inheritance: s.inheritance,
            inherited_source: v.inherited_source,
            inherited_value: hashed(&v.inherited),
            is_experimental: s.is_experimental,
            is_override: v.own.is_some(),
            is_persist: true,
            is_secret: s.is_secret,
            is_settings: s.is_settings,
            label: &s.label,
            own_value: v.own.as_ref().map(hashed),
            owner: &s.owner,
            parent: s.parent.as_deref(),
            scope,
            scopes: &s.scopes,
            source: v.source,
            kind: s.kind,
            value: hashed(&v.value),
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
        let own = overlay.access(self.field).filter(|value| !value.is_null());
        self.resolved.own = own.map(Cow::into_owned);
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
            field.section.wire(),
            field.key.wire()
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

/// Whose settings a revision is about. The keys are in order, because a revision hashes them.
#[derive(Clone, Copy, Debug, Serialize)]
pub struct RevisionTarget<'a> {
    pub label: &'a str,
    pub project_id: Option<&'a str>,
    pub root: Option<&'a str>,
    pub scope: SettingScope,
    pub target_id: Option<&'a str>,
}

/// A value in the hash of a revision. A secret text is a keyed digest there.
#[derive(Serialize)]
#[serde(untagged)]
enum Hashable<'a> {
    Plain(Ordered<&'a Value>),
    Secret(String),
}

impl<'a> Hashable<'a> {
    fn new(value: &'a Value, is_secret: bool, key: &[u8; 32]) -> Self {
        match value.as_str() {
            Some(text) if is_secret => {
                Self::Secret(vis_codec::etag::hmac_sha256_hex(key, &[text.as_bytes()]))
            }
            _ => Self::Plain(Ordered(value)),
        }
    }
}

/// A wire type in the hash of a revision. Its own keys have another order.
fn sorted(value: &impl Serialize) -> Ordered<Value> {
    Ordered(json!(value))
}

/// A toggle in the hash of a revision, with its keys in order.
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag is a field of the hash"
)]
#[derive(Serialize)]
struct HashedToggle<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    channels: Option<Vec<&'a str>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    choices: Option<&'a [String]>,
    default: Ordered<&'a Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    editor: Option<SettingEditor>,
    #[serde(skip_serializing_if = "Option::is_none")]
    editor_options: Option<Ordered<Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    group: Option<SettingGroup>,
    id: &'a str,
    inheritance: SettingInheritance,
    inherited_source: SettingSource,
    inherited_value: Hashable<'a>,
    is_experimental: bool,
    is_override: bool,
    is_persist: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    is_secret: bool,
    is_settings: bool,
    label: &'a str,
    own_value: Option<Hashable<'a>>,
    owner: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    parent: Option<&'a str>,
    scope: SettingScope,
    scopes: &'a [SettingScope],
    source: SettingSource,
    #[serde(rename = "type")]
    kind: SettingType,
    value: Hashable<'a>,
}

/// What the hash of a revision covers, with its keys in order.
#[derive(Serialize)]
struct Hashed<'a> {
    access: Vec<Ordered<Value>>,
    agent: Option<&'a str>,
    machine: Option<&'a str>,
    target: RevisionTarget<'a>,
    toggles: Vec<HashedToggle<'a>>,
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

impl<'a> RevisionInput<'a> {
    fn hashed(self, key: &[u8; 32]) -> Hashed<'a> {
        let scope = self.scope;
        let access = self.access.iter().map(|r| sorted(&r.wire(scope)));
        let toggles = self.toggles.iter().map(|r| r.revision_data(scope, key));
        Hashed {
            access: access.collect(),
            agent: self.agent,
            machine: self.machine,
            target: self.target,
            toggles: toggles.collect(),
        }
    }
}

pub fn revision(input: RevisionInput<'_>, key: &[u8; 32]) -> String {
    vis_codec::etag::sha256_hex(canonical_json_str(&input.hashed(key)).as_bytes())
}

pub const AGENT_ENV_LOCK: &str =
    "The environment variable VIS_AGENT_NAME sets the agent name. You cannot change it here.";
pub const AGENT_CONFIG_LOCK: &str =
    "The operator of this gateway locked the agent name. You cannot change it here.";

/// The names of this gateway in one config layer. The schema reports a value of another type.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Names<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    agent_name: Option<Cow<'a, str>>,
    #[serde(deserialize_with = "foreign::flag")]
    agent_name_locked: Option<bool>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    machine_name: Option<Cow<'a, str>>,
}

/// The name in `text` when the schema accepts it for `key`.
/// The agent name or the machine name, when the schema accepts it.
pub fn valid_name(key: Key, text: &str) -> Option<String> {
    validate_at(&[key.wire()], text).ok()?;
    Some(text.trim().to_owned())
}

pub fn agent_name(config: &Config) -> Setting {
    let state: Names<'_> = foreign::view(config.layer(Tier::State));
    let yaml: Names<'_> = foreign::view(config.layer(Tier::GlobalYaml));
    let env = config
        .env(Var::AgentName.name())
        .and_then(|name| valid_name(Key::AgentName, name.trim()));
    let locked = state.agent_name_locked.or(yaml.agent_name_locked) == Some(true);
    let merged = config.raw();
    let merged: Names<'_> = foreign::view(&merged);
    let shared = if locked {
        &yaml.agent_name
    } else {
        &merged.agent_name
    };
    let saved = state.agent_name.as_ref().or(shared.as_ref());
    let name = env
        .clone()
        .or_else(|| valid_name(Key::AgentName, saved?))
        .unwrap_or_else(|| "Vis".into());
    let inherited = yaml.agent_name.unwrap_or("Vis".into());
    let lock = if env.is_some() {
        Some(AGENT_ENV_LOCK)
    } else {
        locked.then_some(AGENT_CONFIG_LOCK)
    };
    let own = state.agent_name.map(|name| Value::from(name.into_owned()));
    Setting {
        description: Some("Shared by all clients of this gateway. Overrides project names.".into()),
        value: Nullable::Value(name.into()),
        max_length: Some(80),
        editor: Some(SettingEditor::Text),
        is_override: Some(own.is_some()),
        own_value: own.into(),
        inherited_value: Nullable::Value(inherited.into_owned().into()),
        inherited_source: Some(SettingSource::Default),
        applies: Some(SettingApplies::NextTurn),
        lock_reason: lock.map(str::to_owned),
        ..Setting::new(
            Key::AgentName.wire().into(),
            "Agent name".into(),
            SettingType::String,
        )
    }
}

/// The global value of a built-in setting: `state.yml`, then `config.yml`,
/// then the default. A value that the setting does not accept is skipped.
pub fn global_value(config: &Config, setting: BuiltIn) -> Value {
    let spec = setting.spec();
    [Tier::State, Tier::GlobalYaml]
        .into_iter()
        .find_map(|tier| {
            let value = super::files::toggles(config.layer(tier))?.get(&spec.id)?;
            spec.coerce(value)
        })
        .unwrap_or(Cow::Borrowed(&spec.default))
        .into_owned()
}

pub fn effective_machine_name(config: &Config) -> Option<String> {
    machine_environment(config).or_else(|| saved_machine_name(config))
}

fn saved_machine_name(config: &Config) -> Option<String> {
    let name = |tier| foreign::view::<Names<'_>>(config.layer(tier)).machine_name;
    let name = name(Tier::State).or_else(|| name(Tier::GlobalYaml))?;
    valid_name(Key::MachineName, &name)
}

fn machine_environment(config: &Config) -> Option<String> {
    config
        .env(Var::MachineName.name())
        .and_then(|name| valid_name(Key::MachineName, name.trim()))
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
            Key::MachineName.wire().into(),
            "Machine name".into(),
            SettingType::String,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_codec::wire::ordered_json_str;

    /// A client keeps a revision across an update of the gateway, so a field at another place in a
    /// struct must not change the hash.
    #[test]
    fn a_revision_hashes_the_keys_in_order() {
        let raw = json!({"toggles":{"bash":false,"reasoning_level":"high"},
            "jail":{"enabled":true,"filesystem":{"write":["/b"],"read":["/ż"]}}});
        let layer = Layer {
            scope: SettingScope::Global,
            raw: &raw,
            stored: None,
        };
        let toggles: Vec<_> = builtins()
            .iter()
            .map(|spec| ToggleRow::resolve(Cow::Borrowed(spec), &[layer], 0))
            .collect();
        let access = ACCESS.map(|field| AccessRow::resolve(field, &[layer], 0));
        let input = RevisionInput {
            scope: SettingScope::Global,
            target: RevisionTarget {
                label: "Global",
                project_id: None,
                root: Some("/x/ł"),
                scope: SettingScope::Global,
                target_id: None,
            },
            toggles: &toggles,
            access: &access,
            agent: Some("Vis"),
            machine: None,
        };
        let hashed = input.hashed(&[7; 32]);
        assert_eq!(
            canonical_json_str(&hashed),
            ordered_json_str(&json!(hashed))
        );
    }

    #[test]
    fn the_text_of_a_revision_keeps_its_bytes() {
        let text = |spec: Value, group, own: Option<Value>| {
            let spec = SettingSpec {
                group,
                ..SettingSpec::extension(&spec, "fixture", false).unwrap()
            };
            let resolved = ResolvedValue {
                value: own.clone().unwrap_or_else(|| spec.default.clone()),
                source: SettingSource::Global,
                own,
                inherited: spec.default.clone(),
                inherited_source: SettingSource::Default,
            };
            let row = ToggleRow {
                spec: Cow::Owned(spec),
                resolved,
            };
            let row = row.revision_data(SettingScope::Session, &[7; 32]);
            let text = canonical_json_str(&row);
            assert_eq!(text, ordered_json_str(&json!(row)), "the keys are in order");
            text
        };
        assert_eq!(
            text(json!({"id":"a","label":"A","default":false}), None, None),
            concat!(
                r#"{"default":false,"id":"a","inheritance":"override","#,
                r#""inherited_source":"default","inherited_value":false,"#,
                r#""is_experimental":false,"is_override":false,"is_persist":true,"#,
                r#""is_settings":true,"label":"A","own_value":null,"owner":"fixture","#,
                r#""scope":"session","scopes":["global"],"source":"global","#,
                r#""type":"boolean","value":false}"#
            )
        );
        let secret = json!({"id":"b","label":"B","type":"string","default":"x","is_secret":true,
            "description":"D","parent":"a","editor":"presets",
            "choices":["x","y"],"channels":["stable","beta"],"editor_options":
            {"slots":[{"id":"finish","label":"Finish"}],"builtin":[]}});
        assert_eq!(
            text(secret, Some(SettingGroup::Skills), Some(json!("y"))),
            concat!(
                r#"{"channels":["beta","stable"],"choices":["x","y"],"default":"x","#,
                r#""description":"D","editor":"presets","editor_options":{"builtin":[],"#,
                r#""slots":[{"id":"finish","label":"Finish"}]},"group":"skills","id":"b","#,
                r#""inheritance":"override","inherited_source":"default","inherited_value":"#,
                r#""5b29e7ebdee0465c31c16b2fca787e1588ec74bd4c3e9f479103b2392c677d06","#,
                r#""is_experimental":false,"is_override":true,"is_persist":true,"#,
                r#""is_secret":true,"is_settings":true,"label":"B","own_value":"#,
                r#""35af49c403c756bc8ba08a2b9e690844739b6043961bd14f3b5ffe811bafa603","#,
                r#""owner":"fixture","parent":"a","scope":"session","scopes":["global"],"#,
                r#""source":"global","type":"string","value":"#,
                r#""35af49c403c756bc8ba08a2b9e690844739b6043961bd14f3b5ffe811bafa603"}"#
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
            // Only Vis gives its own settings a place on the page.
            (json!({"default":false,"group":"Fixture tools"}), true),
            (json!({"default":false,"group":"sounds"}), true),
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
            let spec = SettingSpec::extension(&row, "fixture", true).ok();
            assert_eq!(spec.is_some(), is_setting, "{row}");
            assert!(spec.is_none_or(|spec| spec.owner == "fixture"
                && spec.is_external
                && spec.group.is_none()));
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
