use super::common::*;
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::{ApiFuture, SettingTarget},
    store::{SettingChanges, SettingOwner, StoreError},
};
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use vis_config::{
    Config, ConfigError, ConfigSources, Tier,
    settings::{self, ACCESS, AccessField, Layer, ToggleRow, Values},
    validate, validate_setting_value,
};

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/settings", list),
    (Method::Post, "/v1/settings", set),
    (Method::Patch, "/v1/settings", batch),
    (Method::Post, "/v1/settings/:id/preview", preview),
];

#[derive(Debug)]
pub(super) struct Target {
    pub(super) root: Option<String>,
    pub(super) scope: String,
    pub(super) id: Option<String>,
    label: String,
    project: Option<(String, String)>,
    group: Option<(String, String)>,
    provider: Option<String>,
}
pub(super) fn owner_scope(owner: &SettingOwner) -> &'static str {
    match owner {
        SettingOwner::Global => "global",
        SettingOwner::Project(_) => "project",
        SettingOwner::Group(_) => "group",
        SettingOwner::Session(_) => "session",
    }
}

impl Target {
    fn settings(&self, sources: ConfigSources) -> SettingTarget<'_> {
        SettingTarget {
            root: self.root.as_deref(),
            id: self.id.as_deref(),
            scope: &self.scope,
            sources,
        }
    }

    pub(super) fn owners(&self) -> Vec<SettingOwner> {
        let mut owners = vec![SettingOwner::Global];
        if let Some((id, _)) = &self.project {
            owners.push(SettingOwner::Project(id.clone()));
        }
        if let Some((id, _)) = &self.group {
            owners.push(SettingOwner::Group(id.clone()));
        }
        if self.scope == "session"
            && let Some(id) = &self.id
        {
            owners.push(SettingOwner::Session(id.clone()));
        }
        owners
    }

    fn identity(&self) -> Value {
        json!({"scope":self.scope,"target_id":self.id,"label":self.label,"root":self.root,"project_id":self.project.as_ref().map(|p| &p.0),"group_id":self.group.as_ref().map(|p| &p.0)})
    }
    fn lineage(&self) -> Vec<Value> {
        let mut lineage = vec![json!({"scope":"global","label":"Machine"})];
        for (scope, owner) in [("project", &self.project), ("group", &self.group)] {
            if let Some((id, label)) = owner {
                lineage.push(json!({"scope":scope,"target_id":id,"label":label}));
            }
        }
        if self.scope == "session" {
            lineage.push(json!({"scope":"session","target_id":self.id,"label":self.label}));
        }
        lineage
    }
    fn owner(&self) -> Option<SettingOwner> {
        let id = self.id.clone()?;
        match self.scope.as_str() {
            "group" => Some(SettingOwner::Group(id)),
            "session" => Some(SettingOwner::Session(id)),
            _ => None,
        }
    }
}

fn setting_error(
    status: u16,
    kind: &'static str,
    message: impl Into<String>,
    id: Option<&str>,
) -> ApiError {
    ApiError::new(status, kind, message)
        .extra("id", json!(id))
        .extra("field_errors", Value::Null)
}
fn failure(status: u16, message: impl Into<String>, id: Option<&str>) -> ApiError {
    setting_error(status, "invalid-setting", message, id)
}
fn unknown(id: &str) -> ApiError {
    ApiError::new(404, "unknown-setting", "No setting in this scope").extra("id", id)
}
fn stale() -> ApiError {
    setting_error(
        409,
        "settings/conflict",
        ConfigError::Conflict.to_string(),
        None,
    )
}
fn file_error(error: ConfigError) -> ApiError {
    match error {
        ConfigError::Conflict => stale(),
        ConfigError::Alias => failure(400, error.to_string(), None),
        ConfigError::NoRoot => failure(409, error.to_string(), None),
        ConfigError::Disabled => {
            setting_error(409, "config/source-disabled", error.to_string(), None)
        }
        ConfigError::Invalid { .. } => failure(400, error.to_string(), None),
        ConfigError::Io => ApiError::new(500, "internal-error", error.to_string()),
    }
}

fn target<'a>(g: &'a Gateway, scope: &'a str, id: Option<&'a str>) -> ApiFuture<'a, Target> {
    Box::pin(async move {
        let id = id.map(str::trim).filter(|s| !s.is_empty());
        let mut result = Target {
            scope: scope.into(),
            id: id.map(str::to_owned),
            label: "Global".into(),
            root: None,
            project: None,
            group: None,
            provider: None,
        };
        if scope == "global" {
            return if id.is_none() {
                Ok(result)
            } else {
                Err(failure(
                    400,
                    "Global settings do not take a target id",
                    None,
                ))
            };
        }
        if !settings::SCOPES.contains(&scope) {
            return Err(setting_error(
                400,
                "invalid-scope",
                "Unknown settings scope",
                None,
            ));
        }
        let id = id.ok_or_else(|| failure(400, "Settings target not found", None))?;
        let absent = || failure(404, "Settings target not found", None);
        let store = &g.services().store;
        let mut project;
        let mut group = None;
        match scope {
            "project" => {
                project = if valid_uuid(id) {
                    store.project_get(id.to_ascii_lowercase()).await?
                } else {
                    None
                };
                if project.is_none() {
                    let root = g.services().sessions.canonical_root(id.into()).await?;
                    project = store.project_by_root(None, root).await?;
                }
                let found = project.as_ref().ok_or_else(absent)?;
                result.id = Some(found.id.clone());
                result.label = found.name.clone();
            }
            "group" => {
                let found = store.group_get(id.into()).await?.ok_or_else(absent)?;
                project = store.project_get(found.project_id.clone()).await?;
                result.label = found.name.clone();
                group = Some((found.id, found.name));
            }
            _ => {
                let found = if valid_uuid(id) {
                    store.session_scope(id.to_ascii_lowercase()).await?
                } else {
                    None
                }
                .ok_or_else(absent)?;
                result.root = found.root;
                project = if let Some(pid) = found.session.project_id {
                    store.project_get(pid).await?
                } else if let Some(root) = &result.root {
                    store.project_by_root(None, root.clone()).await?
                } else {
                    None
                };
                result.id = Some(found.session.id);
                result.label = found.session.title.unwrap_or_else(|| "Global".into());
                result.provider = found
                    .session
                    .model_pref
                    .as_ref()
                    .and_then(|pin| pin["provider"].as_str())
                    .map(str::to_owned);
                if let Some(gid) = found.session.group_id {
                    let name = store
                        .group_get(gid.clone())
                        .await?
                        .map(|g| g.name)
                        .unwrap_or_else(|| "Global".into());
                    group = Some((gid, name));
                }
            }
        }
        if let Some(project) = project {
            result.root = project.root.or(result.root);
            result.project = Some((project.id, project.name));
        }
        result.group = group;
        Ok(result)
    })
}

pub(super) fn request_target<'a>(
    g: &'a Gateway,
    req: &'a Request,
    body: &'a Value,
) -> ApiFuture<'a, Target> {
    Box::pin(async move {
        let scope = body["scope"]
            .as_str()
            .map(str::to_owned)
            .or_else(|| req.query_raw("scope"));
        let id = body["target_id"]
            .as_str()
            .map(str::to_owned)
            .or_else(|| req.query_str("target_id"));
        target(g, scope.as_deref().unwrap_or("global"), id.as_deref()).await
    })
}

/// Read an effective built-in setting with the same scope rules as the catalog.
pub(crate) async fn effective_setting(
    gateway: &Gateway,
    sid: Option<&str>,
    key: &str,
) -> Result<Option<Value>, ApiError> {
    let Some(spec) = settings::builtins().iter().find(|spec| spec.id == key) else {
        return Ok(None);
    };
    let scope = if sid.is_some() { "session" } else { "global" };
    let target = target(gateway, scope, sid).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&target, &project);
    let spec = inputs.with_default(&target, spec.clone());
    Ok(Some(
        ToggleRow::resolve(spec, &layers, usize::MAX)
            .current()
            .value
            .clone(),
    ))
}

/// Resolve routing and footer controls from one read, without loading the host catalog.
pub(super) struct CreationSettings {
    pub routing: Value,
    pub fallback: bool,
    pub controls: BTreeMap<String, Value>,
}

pub(super) async fn creation_settings(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<CreationSettings, ApiError> {
    let session = &facts.session;
    let scope = Target {
        scope: "session".into(),
        id: Some(session.id.clone()),
        root: facts.root.clone(),
        group: session.group_id.clone().map(|id| (id, String::new())),
        provider: session
            .model_pref
            .as_ref()
            .and_then(|pin| pin["provider"].as_str())
            .map(str::to_owned),
        project: None,
        label: String::new(),
    };
    let inputs = SettingInputs::read(g, &scope).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&scope, &project);
    let mut result = CreationSettings {
        routing: Value::Null,
        fallback: true,
        controls: BTreeMap::new(),
    };
    for spec in settings::builtins() {
        let id = spec.id.as_str();
        let row = match id {
            "simplified_thinking_modes" => if inputs.sources.global {
                ToggleRow::resolve(spec.clone(), &layers, usize::MAX)
            } else {
                let global = target(g, "global", None).await?;
                let global_inputs = SettingInputs::read(g, &global).await?;
                ToggleRow::resolve(
                    spec.clone(),
                    &global_inputs.layers(&global, &Value::Null),
                    usize::MAX,
                )
            }
            .wire("global"),
            "model_routing" | "provider_fallback" => {
                let resolved = ToggleRow::resolve(spec.clone(), &layers, usize::MAX);
                if id == "model_routing" {
                    result.routing = resolved.current().value.clone();
                } else {
                    result.fallback = resolved.current().value != false;
                }
                continue;
            }
            "reasoning_level" | "reasoning_effort" | "verbosity" | "thinking_summary"
            | "codex_fast_mode" => ToggleRow::resolve(
                inputs.with_default(&scope, spec.clone()),
                &layers,
                layers.len().saturating_sub(1),
            )
            .wire("session"),
            _ => continue,
        };
        result.controls.insert(id.into(), row);
    }
    Ok(result)
}

/// Read the session values of the settings with these specs. Unlike the
/// catalog, this does not ask the host for its settings.
pub(crate) async fn session_spec_values(
    gateway: &Gateway,
    sid: &str,
    specs: Vec<vis_config::SettingSpec>,
) -> Result<BTreeMap<String, Value>, ApiError> {
    if specs.is_empty() {
        return Ok(BTreeMap::new());
    }
    let target = target(gateway, "session", Some(sid)).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&target, &project);
    let own = layers
        .iter()
        .rposition(|layer| layer.scope == target.scope)
        .unwrap_or(usize::MAX);
    Ok(specs
        .into_iter()
        .map(|spec| {
            let row = ToggleRow::resolve(inputs.with_default(&target, spec), &layers, own);
            (row.spec.id.clone(), row.current().value.clone())
        })
        .collect())
}

/// Read the global values of settings that the gateway registered at run time.
pub(crate) async fn global_values(
    gateway: &Gateway,
    specs: &[vis_config::SettingSpec],
) -> Result<BTreeMap<String, Value>, ApiError> {
    if specs.is_empty() {
        return Ok(BTreeMap::new());
    }
    let target = target(gateway, "global", None).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&target, &project);
    Ok(specs
        .iter()
        .map(|spec| {
            let row = ToggleRow::resolve(spec.clone(), &layers, usize::MAX);
            (spec.id.clone(), row.current().value.clone())
        })
        .collect())
}

/// Built-in specs first, then app specs, then host specs. An id takes its first spec.
fn catalog_specs(
    apps: Vec<vis_config::SettingSpec>,
    host: Vec<vis_config::SettingSpec>,
) -> Vec<vis_config::SettingSpec> {
    let mut specs = settings::builtins().to_vec();
    for spec in apps.into_iter().chain(host) {
        if specs.iter().all(|known| known.id != spec.id) {
            specs.push(spec);
        }
    }
    specs
}

struct SettingInputs {
    config: Config,
    sources: ConfigSources,
    group: Option<Values>,
    session: Option<Values>,
}

impl SettingInputs {
    async fn read(g: &Gateway, target: &Target) -> Result<Self, ApiError> {
        let service = &g.services().configuration;
        let mut paths = service.paths.clone();
        if target.scope != "global" {
            paths.root = target.root.clone();
        }
        let store = &g.services().store;
        let group = if let Some((id, _)) = &target.group {
            Some(store.settings_read(SettingOwner::Group(id.clone())).await?)
        } else {
            None
        };
        let session = if target.scope == "session" {
            Some(
                store
                    .settings_read(
                        target
                            .owner()
                            .ok_or_else(|| failure(404, "Settings target not found", None))?,
                    )
                    .await?,
            )
        } else {
            None
        };
        let sources = ConfigSources::from_saved(
            session
                .as_ref()
                .and_then(|values| values.get(vis_config::SESSION_SOURCES)),
        );
        let config = Config::read(service.files.clone(), paths, sources)
            .await
            .map_err(file_error)?;
        Ok(Self {
            config,
            sources,
            group,
            session,
        })
    }

    fn layers<'a>(&'a self, target: &Target, project: &'a Value) -> Vec<Layer<'a>> {
        let mut layers = vec![
            Layer {
                scope: "global",
                raw: self.config.layer(Tier::GlobalYaml),
                stored: None,
            },
            Layer {
                scope: "global",
                raw: self.config.layer(Tier::State),
                stored: None,
            },
        ];
        if target.root.is_some() {
            layers.extend([
                Layer {
                    scope: "project",
                    raw: self.config.layer(Tier::ProjectYaml),
                    stored: None,
                },
                Layer {
                    scope: "project",
                    raw: project,
                    stored: None,
                },
            ]);
        }
        for (scope, stored) in [
            ("group", self.group.as_ref()),
            ("session", self.session.as_ref()),
        ] {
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

    fn with_default(
        &self,
        target: &Target,
        mut spec: vis_config::SettingSpec,
    ) -> vis_config::SettingSpec {
        let request_level = match spec.id.as_str() {
            "reasoning_level" => true,
            "reasoning_effort" => false,
            _ => return spec,
        };
        let [level, effort] = self.config.reasoning_defaults(target.provider.as_deref());
        let choice = if request_level { level } else { effort };
        if target.scope == "session"
            && let Some(choice) = &choice
            && spec
                .choices
                .as_ref()
                .is_some_and(|choices| choices.contains(choice))
        {
            spec.default = json!(choice);
        }
        spec
    }
}

/// Read only a public, built-in scalar in the worker's own session.
pub async fn session_setting(gateway: &Gateway, sid: &str, key: &str) -> Result<Value, ApiError> {
    if !settings::builtins().iter().any(|spec| {
        spec.id == key
            && !spec.is_secret
            && !spec.is_external
            && matches!(spec.kind.as_str(), "boolean" | "string" | "select")
    }) {
        return Err(ApiError::new(
            404,
            "unknown-setting",
            "No public session setting has this ID.",
        ));
    }
    let target = target(gateway, "session", Some(sid)).await?;
    let settings = Resolved::read(gateway, target).await?;
    settings
        .toggles
        .iter()
        .find(|row| row.spec.id == key && !row.spec.is_secret && !row.spec.is_external)
        .map(|row| &row.current().value)
        .filter(|value| !value.is_array() && !value.is_object())
        .cloned()
        .ok_or_else(|| {
            ApiError::new(
                404,
                "unknown-setting",
                "No public session setting has this ID.",
            )
        })
}

/// The resolved values of the host settings of a session whose IDs start with
/// `prefix`, such as the skill switches.
pub(crate) async fn session_values(
    gateway: &Gateway,
    sid: &str,
    prefix: &str,
) -> Result<BTreeMap<String, Value>, ApiError> {
    let target = target(gateway, "session", Some(sid)).await?;
    let settings = Resolved::read(gateway, target).await?;
    Ok(settings
        .toggles
        .iter()
        .filter(|row| row.spec.id.starts_with(prefix))
        .map(|row| (row.spec.id.clone(), row.current().value.clone()))
        .collect())
}

struct Resolved {
    target: Target,
    config: Config,
    sources: ConfigSources,
    toggles: Vec<ToggleRow>,
    change_hooks: BTreeSet<String>,
    skill_sources: BTreeMap<String, String>,
    extension_sections: Vec<Value>,
    access: Vec<Value>,
    agent: Value,
    machine: Value,
    revision: String,
    own: Values,
}

impl Resolved {
    fn read<'a>(g: &'a Gateway, target: Target) -> ApiFuture<'a, Self> {
        Box::pin(async move {
            let inputs = SettingInputs::read(g, &target).await?;
            let SettingInputs {
                config,
                sources,
                group,
                session,
            } = &inputs;
            // `jail.secrets_redact` is one switch for every session, from the global layer.
            g.set_secrets_redact(crate::secrets::redact_setting(&config.global_raw()));
            // `jail.enabled` may have changed: each session reads it again on next use.
            g.secrets().borrow_mut().reset();
            let own = session
                .as_ref()
                .or(group.as_ref())
                .cloned()
                .unwrap_or_default();
            let project = config.project_raw();
            let access_layers = inputs.layers(&target, &project);
            let host = g
                .services()
                .configuration
                .settings
                .catalog(target.settings(*sources))
                .await?;
            let own_index = access_layers
                .iter()
                .rposition(|l| l.scope == target.scope)
                .unwrap_or(usize::MAX);
            let specs = catalog_specs(g.views().app_settings(), host.specs).into_iter();
            let toggles: Vec<_> = specs
                .map(|spec| {
                    let spec = inputs.with_default(&target, spec);
                    if spec.is_external {
                        // The owner supplies the only saved value for this setting.
                        let layer = Layer {
                            scope: "project",
                            raw: &Value::Null,
                            stored: Some(&host.external),
                        };
                        let own = if target.scope == "project" {
                            0
                        } else {
                            usize::MAX
                        };
                        return ToggleRow::resolve(spec, &[layer], own);
                    }
                    if target.scope == "project" {
                        // A project without a session root has no project files.
                        let (inherited, overlay) =
                            match (access_layers.get(..3), target.root.as_ref()) {
                                (Some(inherited), Some(_)) => (
                                    inherited,
                                    Layer {
                                        scope: "project",
                                        raw: config.layer(Tier::Overlay),
                                        stored: None,
                                    },
                                ),
                                _ => (
                                    access_layers.as_slice(),
                                    Layer {
                                        scope: "project",
                                        raw: &Value::Null,
                                        stored: None,
                                    },
                                ),
                            };
                        ToggleRow::resolve_project(spec, &access_layers, inherited, overlay)
                    } else {
                        ToggleRow::resolve(spec, &access_layers, own_index)
                    }
                })
                .collect();
            let access: Vec<_> = ACCESS
                .iter()
                .map(|f| {
                    // Merged project definitions supply the effective value. The separate
                    // overlay is the only project tier that supplies an own value.
                    let mut row =
                        settings::access_row(*f, &access_layers, own_index, &target.scope);
                    if target.scope == "project" {
                        let own = config.layer(Tier::Overlay)[f.section]
                            .get(f.key)
                            .filter(|v| !v.is_null());
                        row["own_value"] = own.map_or(Value::Null, |v| v.clone());
                        row["is_override"] = json!(own.is_some());
                    }
                    row
                })
                .collect();
            let agent = settings::agent_name(config);
            let machine = settings::machine_name(config);
            let global = target.scope == "global";
            let revision = settings::revision(
                &target.identity(),
                &toggles,
                &access,
                global.then(|| agent["value"].as_str()).flatten(),
                global.then(|| machine["own_value"].as_str()).flatten(),
                &g.settings_secret_key(),
            );
            Ok(Self {
                target,
                config: inputs.config,
                sources: inputs.sources,
                toggles,
                change_hooks: host.change_hooks,
                skill_sources: host.skill_sources,
                extension_sections: host.sections,
                access,
                agent,
                machine,
                revision,
                own,
            })
        })
    }

    fn access_wire(&self, g: &Gateway, row: &Value) -> Value {
        let mut row = row.clone();
        if row["editor"] == "tools" {
            row["suggestions"] = json!(
                g.services()
                    .configuration
                    .settings
                    .tool_names(self.target.root.as_deref())
            );
        }
        row
    }

    fn get(&self, g: &Gateway, id: &str, context: Option<&Self>) -> Option<Value> {
        if let Some(row) = self.access.iter().find(|r| r["id"] == id) {
            return Some(self.access_wire(g, row));
        }
        if self.target.scope == "global" {
            if id == "agent_name" {
                return Some(self.agent.clone());
            }
            if id == "machine_name" {
                return Some(self.machine.clone());
            }
        }
        let row = self
            .toggles
            .iter()
            .find(|r| r.spec.id == id && r.spec.allows(&self.target.scope))?;
        Some(self.toggle_wire(row, context))
    }

    fn related(&self, context: &Self) -> bool {
        let same = |a: &Option<(String, String)>, b: &Option<(String, String)>| {
            a.as_ref().map(|p| &p.0) == b.as_ref().map(|p| &p.0)
        };
        match self.target.scope.as_str() {
            "global" => true,
            "project" => same(&self.target.project, &context.target.project),
            "group" => same(&self.target.group, &context.target.group),
            _ => false,
        }
    }

    fn toggle_wire(&self, row: &ToggleRow, context: Option<&Self>) -> Value {
        let mut wire = row.wire(&self.target.scope);
        if let Some(other) = context
            .filter(|c| self.related(c))
            .and_then(|c| c.toggles.iter().find(|r| r.spec.id == row.spec.id))
        {
            let rank = |scope: &str| settings::SCOPES.iter().position(|s| *s == scope);
            let v = other.current();
            if rank(&v.source) > rank(&self.target.scope) {
                let mut override_by = json!({"scope":v.source});
                if row.spec.kind == "boolean" {
                    override_by["enabled"] = json!(v.value != false && !v.value.is_null());
                } else if !row.spec.is_secret {
                    override_by["value"] = v.value.clone();
                }
                wire["overridden_by"] = override_by;
            }
        }
        wire
    }

    fn catalog(
        &self,
        g: &Gateway,
        channel: Option<&str>,
        context: Option<&Self>,
        errors: &BTreeMap<String, String>,
    ) -> Value {
        let scope = &self.target.scope;
        let global = scope == "global";
        let lineage = self.target.lineage();
        let mut sections: Vec<_> = self.extension_sections.iter().collect();
        let is_extension = |row: &ToggleRow| sections.iter().any(|s| s["name"] == row.spec.owner);
        let simplified = !self
            .toggles
            .iter()
            .any(|r| r.spec.id == "simplified_thinking_modes" && r.current().value == false);
        let other = if simplified {
            "reasoning_effort"
        } else {
            "reasoning_level"
        };
        let mut by_group: BTreeMap<String, Vec<Value>> = BTreeMap::new();
        let mut by_source: BTreeMap<&str, Vec<Value>> = BTreeMap::new();
        let mut by_extension: BTreeMap<String, Vec<Value>> = BTreeMap::new();
        for row in &self.toggles {
            let spec = &row.spec;
            if spec.id == other
                || spec.group.as_deref() == Some("mcp")
                || (!spec.is_settings && (global || scope == "session"))
            {
                continue;
            }
            if let Some(channel) = channel.filter(|c| !["all", "*"].contains(c))
                && let Some(channels) = &spec.channels
                && !channels.iter().any(|c| c == channel)
            {
                continue;
            }
            let extension = is_extension(row);
            let decided = if spec.allows(scope) {
                None
            } else {
                if global || !extension {
                    continue;
                }
                let Some(layer) = lineage.iter().rev().find(|l| {
                    l["scope"]
                        .as_str()
                        .is_some_and(|s| s != scope && spec.allows(s))
                }) else {
                    continue;
                };
                Some(layer)
            };
            let mut wire = self.toggle_wire(row, context);
            if let Some(decided) = decided {
                wire["decided_in"] = decided.clone();
            }
            if let Some(error) = errors.get(&spec.id) {
                wire["change_error"] = json!(error);
            }
            if !extension && let Some(source) = self.skill_sources.get(&spec.id) {
                by_source.entry(source).or_default().push(wire);
                continue;
            }
            let target = if extension {
                by_extension.entry(spec.owner.clone())
            } else {
                by_group.entry(spec.group.as_deref().unwrap_or("other").into())
            };
            target.or_default().push(wire);
        }
        let mut groups = Vec::new();
        let mut general = Vec::new();
        for key in ["session", "apps", "sounds", "voice", "experimental"] {
            general.extend(by_group.remove(key).unwrap_or_default());
        }
        section(&mut groups, "general", "General", general);
        section(
            &mut groups,
            "providers",
            "Providers",
            by_group.remove("provider").unwrap_or_default(),
        );
        let mut access: Vec<_> = self.access.iter().map(|r| self.access_wire(g, r)).collect();
        access.extend(by_group.remove("sandbox").unwrap_or_default());
        section(&mut groups, "permissions", "Permissions", access);
        for (source, rows) in by_source {
            section(&mut groups, &format!("skills:{source}"), source, rows);
        }
        for (key, rows) in by_group {
            let title = key.replace(['-', '_'], " ");
            let title = title
                .get(..1)
                .map(|p| p.to_ascii_uppercase() + title.get(1..).unwrap_or_default())
                .unwrap_or(title);
            section(&mut groups, &key, &title, rows);
        }
        sections.sort_by(|a, b| a["name"].as_str().cmp(&b["name"].as_str()));
        for extension in sections {
            let Some(name) = extension["name"].as_str() else {
                continue;
            };
            let rows = by_extension.remove(name).unwrap_or_default();
            if !rows.is_empty() || extension["status"] != "loaded" {
                groups.push(json!({"id":format!("extension:{name}"), "title":name,"extension":extension,"toggles":nest(rows)}));
            }
        }
        let mut out = json!({"scope":scope,"target_id":self.target.id,"label":self.target.label,"revision":self.revision,"lineage":lineage,"groups":groups});
        if global
            && let Some(context) = context
            && let Some((pid, label)) = &context.target.project
        {
            let mut names: Vec<_> = context
                .extension_sections
                .iter()
                .filter(|s| s["origin"] == "project")
                .filter_map(|s| s["name"].as_str())
                .collect();
            names.sort();
            if !names.is_empty() {
                out["project_extensions"] =
                    json!({"target_id":pid,"label":label,"count":names.len(),"names":names});
            }
        }
        out
    }
}

fn section(groups: &mut Vec<Value>, id: &str, title: &str, rows: Vec<Value>) {
    if !rows.is_empty() {
        groups.push(json!({"id":id,"title":title,"toggles":nest(rows)}));
    }
}

fn nest(rows: Vec<Value>) -> Vec<Value> {
    fn add(i: usize, rows: &[Value], seen: &mut BTreeSet<usize>) -> Option<Value> {
        if !seen.insert(i) {
            return None;
        }
        let mut row = rows.get(i)?.clone();
        let children: Vec<_> = rows
            .iter()
            .enumerate()
            .filter(|(_, r)| r["parent"] == row["id"])
            .filter_map(|(j, _)| add(j, rows, seen))
            .collect();
        if !children.is_empty() {
            row["children"] = json!(children);
        }
        Some(row)
    }
    let mut seen = BTreeSet::new();
    let roots = rows
        .iter()
        .enumerate()
        .filter(|(_, row)| !rows.iter().any(|p| p["id"] == row["parent"]));
    roots
        .chain(rows.iter().enumerate())
        .filter_map(|(i, _)| add(i, &rows, &mut seen))
        .collect()
}

fn context<'a>(
    g: &'a Gateway,
    id: Option<&'a str>,
    strict: bool,
) -> ApiFuture<'a, Option<Resolved>> {
    Box::pin(async move {
        if id.is_none() {
            return Ok(None);
        }
        match target(g, "session", id).await {
            Ok(t) => Ok(Some(Resolved::read(g, t).await?)),
            Err(e) if strict => Err(e),
            Err(_) => Ok(None),
        }
    })
}

async fn read_items(
    g: &Gateway,
    req: &Request,
    ids: Option<&str>,
    global_ids: Option<&str>,
) -> Result<Response, ApiError> {
    let mut keys = BTreeMap::new();
    let lists = ids
        .map(|s| (s, false))
        .into_iter()
        .chain(global_ids.map(|s| (s, true)));
    for (list, global) in lists {
        for id in list.split(',') {
            if id.is_empty()
                || id.len() > 128
                || keys.insert(id, global).is_some()
                || keys.len() > 32
            {
                return Err(invalid("Give up to 32 distinct setting ids"));
            }
        }
    }
    let context = context(g, req.query_str("context_session_id").as_deref(), false).await?;
    let global_scope = req.query_str("target_id").is_none()
        && req.query_raw("scope").is_none_or(|scope| scope == "global");
    let global = if global_ids.is_some() || (ids.is_some() && global_scope) {
        let t = target(g, "global", None).await?;
        Some(Resolved::read(g, t).await?)
    } else {
        None
    };
    let scoped = if ids.is_some() && !global_scope {
        Some(
            async {
                let t = request_target(g, req, &Value::Null).await?;
                Resolved::read(g, t).await
            }
            .await,
        )
    } else {
        None
    };
    let items: serde_json::Map<String, Value> = keys
        .into_iter()
        .map(|(id, is_global)| {
            let resolved = if is_global || global_scope {
                Ok(global.as_ref())
            } else {
                scoped.as_ref().map(Result::as_ref).transpose()
            };
            let item = if settings::setting_id(id) {
                resolved.map_err(ApiError::clone).and_then(|row| {
                    row.and_then(|row| row.get(g, id, context.as_ref()))
                        .ok_or_else(|| unknown(id))
                })
            } else {
                Err(ApiError::new(
                    400,
                    "invalid-setting-id",
                    "Setting id must be lower-case snake_case",
                ))
            };
            let row = match item {
                Ok(row) => json!({"setting":row}),
                Err(error) => json!({"status":error.status,"error":error.envelope().get("error")}),
            };
            (id.to_owned(), row)
        })
        .collect();
    answer(200, json!({"items":items}))
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let ids = req.query_raw("ids");
        let global_ids = req.query_raw("global_ids");
        if ids.is_some() || global_ids.is_some() {
            return read_items(g, req, ids.as_deref(), global_ids.as_deref()).await;
        }
        let context = context(g, req.query_str("context_session_id").as_deref(), false).await?;
        let r = Resolved::read(g, request_target(g, req, &Value::Null).await?).await?;
        answer(
            200,
            r.catalog(
                g,
                req.query_raw("channel").as_deref(),
                context.as_ref(),
                &BTreeMap::new(),
            ),
        )
    })
}

#[derive(Debug)]
struct Change {
    id: String,
    section: Option<&'static str>,
    key: String,
    value: Option<Value>,
    external: bool,
}
impl Change {
    fn setting(id: &str, section: Option<&'static str>, key: &str, value: Option<Value>) -> Self {
        Self {
            id: id.into(),
            section,
            key: key.into(),
            value,
            external: false,
        }
    }
    fn apply(&self, raw: &mut Value) {
        let owner = if let Some(section) = self.section {
            if self.value.is_none() && !raw[section].is_object() {
                return;
            }
            if !raw[section].is_object() {
                raw[section] = json!({});
            }
            &mut raw[section]
        } else {
            raw
        };
        if let Some(owner) = owner.as_object_mut() {
            if let Some(value) = &self.value {
                owner.insert(self.key.clone(), value.clone());
            } else {
                owner.shift_remove(&self.key);
            }
        }
    }
    fn store_key(&self) -> String {
        match self.section {
            None | Some("toggles") => self.key.clone(),
            Some(section) => format!("config:{section}:{}", self.key),
        }
    }
}

fn explicit_name(
    r: &Resolved,
    id: &str,
    body: &Value,
    action: &str,
    batch: bool,
) -> Result<Vec<Change>, ApiError> {
    let agent = id == "agent_name";
    let label = if agent { "Agent name" } else { "Machine name" };
    let bound = if agent { 80 } else { 64 };
    if r.target.scope != "global" {
        return Err(if batch {
            failure(400, format!("{label} belongs to the machine"), Some(id))
        } else {
            ApiError::new(400, "invalid-setting-scope", format!("{label} is global"))
        });
    }
    let locked = body.get("is_locked").filter(|v| !v.is_null());
    if !(matches!(action, "value") || action == "inherit" && (!agent || batch)) {
        let message = if agent {
            "Agent name takes the value action."
        } else {
            "Machine name takes the value action or the inherit action."
        };
        return Err(ApiError::new(400, "invalid-setting-action", message));
    }
    if agent && !batch && locked.is_some_and(|v| !v.is_boolean()) {
        return Err(ApiError::new(
            400,
            "invalid-setting-value",
            "is_locked must be true or false.",
        )
        .extra("id", id));
    }
    if agent
        && let Some(reason) = r.agent["lock_reason"].as_str()
        && (batch || locked.is_none() || reason == settings::AGENT_ENV_LOCK)
    {
        return Err(if batch {
            setting_error(409, "setting-locked", reason, Some(id))
        } else {
            ApiError::new(409, "setting-locked", reason).extra("id", id)
        });
    }
    let value = &body["value"];
    let empty = action == "inherit"
        || (!agent
            && ((!batch && value.is_null())
                || value.as_str().is_some_and(|s| s.trim().is_empty())));
    let selected = if empty {
        None
    } else if let Some(name) = settings::checked_name(id, value) {
        Some(json!(name))
    } else {
        let message = if batch {
            format!("Enter a name of 1–{bound} characters without control characters")
        } else if agent {
            "Agent name must be 1–80 characters, with no control characters.".into()
        } else {
            format!("Machine name must be 1–{bound} characters, with no control characters.")
        };
        return Err(if batch {
            failure(400, message, Some(id))
        } else {
            ApiError::new(400, "invalid-setting-value", message).extra("id", id)
        });
    };
    let mut changes = vec![Change::setting(id, None, id, selected)];
    if agent
        && !batch
        && let Some(locked) = locked
    {
        changes.push(Change::setting(
            id,
            None,
            "agent_name_locked",
            Some(locked.clone()),
        ));
    }
    Ok(changes)
}

fn tool_match(known: &str, given: &str) -> bool {
    fn globe(p: &[u8], s: &[u8]) -> bool {
        let (mut i, mut j, mut star, mut back) = (0, 0, None, 0);
        while let Some(&sj) = s.get(j) {
            if p.get(i).is_some_and(|c| *c != b'*' && *c == sj) {
                i += 1;
                j += 1;
            } else if p.get(i) == Some(&b'*') {
                star = Some(i);
                i += 1;
                back = j;
            } else if let Some(at) = star {
                back += 1;
                j = back;
                i = at + 1;
            } else {
                return false;
            }
        }
        p.iter().skip(i).all(|c| *c == b'*')
    }
    let clean = given
        .split_once('.')
        .map(|(prefix, tail)| format!("{prefix}.{}", tail.replace('-', "_")));
    let given = clean.as_deref().unwrap_or(given);
    globe(given.as_bytes(), known.as_bytes())
        || known.strip_suffix('*').is_some_and(|prefix| {
            given.starts_with(prefix) || globe(given.as_bytes(), prefix.as_bytes())
        })
}

fn prepare<'a>(
    g: &'a Gateway,
    r: &'a Resolved,
    body: &'a Value,
    batch: bool,
) -> ApiFuture<'a, Vec<Change>> {
    Box::pin(async move {
        let id = body["id"].as_str().unwrap_or_default();
        let action = body
            .get("action")
            .map_or("toggle", |v| v.as_str().unwrap_or_default());
        if matches!(id, "agent_name" | "machine_name") {
            return explicit_name(r, id, body, action, batch);
        }
        let host = &g.services().configuration.settings;
        let value = &body["value"];
        let selected;
        let mut change;
        if let Some(field) = ACCESS.iter().find(|f| f.id == id) {
            selected = match action {
                "inherit" => None,
                "value" if !value.is_null() => Some(value.clone()),
                "value" => {
                    return Err(failure(
                        400,
                        "Use inherit instead of null",
                        if batch { Some(id) } else { None },
                    ));
                }
                _ => return Err(failure(400, "Access settings take value or inherit", None)),
            };
            if let Some(values) = selected
                .as_ref()
                .and_then(Value::as_array)
                .filter(|_| field.section == "tools")
            {
                let tools = host.tool_names(r.target.root.as_deref());
                if !tools.is_empty() {
                    let unknown: Vec<_> = values
                        .iter()
                        .filter_map(Value::as_str)
                        .filter(|name| !tools.iter().any(|known| tool_match(known, name)))
                        .collect();
                    if !unknown.is_empty() {
                        return Err(setting_error(
                            400,
                            "tool/unknown",
                            format!(
                                "Unknown tool: {}. Choose a suggested name.",
                                unknown.join(", ")
                            ),
                            None,
                        ));
                    }
                }
            }
            change = Change::setting(id, Some(field.section), field.key, selected);
        } else {
            let get = || r.toggles.iter().find(|r| r.spec.id == id);
            let row = if batch {
                get()
                    .filter(|t| t.spec.allows(&r.target.scope))
                    .ok_or_else(|| {
                        failure(400, "Setting is not available in this scope", Some(id))
                    })?
            } else {
                if !settings::setting_id(id) {
                    return Err(failure(
                        400,
                        "Setting id must be lower-case snake_case",
                        Some(id),
                    ));
                }
                let row = get().ok_or_else(|| failure(404, "Unknown setting", Some(id)))?;
                if !row.spec.allows(&r.target.scope) {
                    return Err(setting_error(
                        400,
                        "invalid-setting-scope",
                        "This setting is not available in that scope",
                        Some(id),
                    ));
                }
                row
            };
            let current = &row.current().value;
            selected = match action {
                "inherit" => None,
                "toggle" if row.spec.kind == "boolean" => {
                    Some(json!(current == false || current.is_null()))
                }
                "cycle" if row.spec.kind == "enum" => {
                    let choices = row
                        .spec
                        .choices
                        .as_deref()
                        .filter(|c| !c.is_empty())
                        .unwrap_or_default();
                    let index = choices
                        .iter()
                        .position(|v| current == v)
                        .map_or(0, |i| (i + 1) % choices.len());
                    choices.get(index).map(|v| json!(v))
                }
                "value" => {
                    if row.spec.kind == "object"
                        && let Some(problem) = row.spec.object_problem(value)
                    {
                        return Err(failure(400, problem, Some(id)));
                    }
                    let chosen = row.spec.coerce(value);
                    if let Some(v) = &chosen {
                        host.check_value(id, v).await?;
                    }
                    chosen
                }
                _ => None,
            };
            if action != "inherit" && selected.is_none() {
                return Err(failure(
                    400,
                    if batch {
                        "Choose a valid setting value"
                    } else {
                        "Invalid setting action or value"
                    },
                    Some(id),
                ));
            }
            change = Change::setting(id, Some("toggles"), id, selected);
            change.external = row.spec.is_external && r.target.scope == "project";
        }
        Ok(vec![change])
    })
}

fn access_value(row: &Value) -> &Value {
    row.get("value").unwrap_or(&row["enabled"])
}
fn field_at<'a>(rows: &'a [Value], field: &AccessField) -> Option<&'a Value> {
    rows.iter().find(|r| r["id"] == field.id)
}

/// A config file can hold a section that is not a map, such as `jail: true`. Then
/// replace it, as `Change::apply` does: validation sees the result.
fn set_access(desired: &mut Value, field: &AccessField, value: Value) {
    if !desired.is_object() {
        *desired = json!({});
    }
    if !desired[field.section].is_object() {
        desired[field.section] = json!({});
    }
    desired[field.section][field.key] = value;
}

fn validate_access<'a>(
    g: &'a Gateway,
    r: &'a Resolved,
    changes: &'a [Change],
    batch: bool,
) -> ApiFuture<'a, ()> {
    Box::pin(async move {
        let access: Vec<_> = changes
            .iter()
            .filter(|c| ACCESS.iter().any(|f| f.id == c.id) && (batch || c.value.is_some()))
            .collect();
        if access.is_empty() {
            return Ok(());
        }
        let host = r.config.global_raw();
        let mut desired = host.clone();
        for field in &ACCESS {
            let Some(row) = field_at(&r.access, field) else {
                continue;
            };
            // Missing keys stay missing: an empty object is not a valid value of every nested schema.
            if row["source"] != "default" {
                set_access(&mut desired, field, access_value(row).clone());
            }
        }
        for change in &access {
            if change.value.is_some() {
                change.apply(&mut desired);
            } else {
                let Some((field, row)) = ACCESS
                    .iter()
                    .find(|f| f.id == change.id)
                    .and_then(|field| Some((field, field_at(&r.access, field)?)))
                else {
                    continue;
                };
                if row["inherited_source"] == "default" {
                    change.apply(&mut desired);
                } else {
                    set_access(&mut desired, field, row["inherited_value"].clone());
                }
            }
        }
        let checked = if validate(&desired).is_err() {
            Err(failure(400, "Invalid access configuration", None))
        } else if r.target.scope == "project" {
            if let Some(root) = &r.target.root {
                g.services()
                    .configuration
                    .settings
                    .check_access(root, &host, &desired)
                    .await
            } else {
                Err(file_error(ConfigError::NoRoot))
            }
        } else {
            Ok(())
        };
        checked.map_err(|mut error| {
            if batch {
                let msg = error.envelope()["error"]["message"]
                    .as_str()
                    .unwrap_or_default()
                    .to_owned();
                error = error.extra(
                    "field_errors",
                    json!(
                        access
                            .into_iter()
                            .map(|c| (c.id.clone(), msg.clone()))
                            .collect::<BTreeMap<_, _>>()
                    ),
                );
            }
            error
        })
    })
}

fn write<'a>(
    g: &'a Gateway,
    r: Resolved,
    changes: &'a [Change],
    batch: bool,
) -> ApiFuture<'a, (Resolved, BTreeMap<String, String>)> {
    Box::pin(async move {
        validate_access(g, &r, changes, batch).await?;
        let local: Vec<_> = changes.iter().filter(|c| !c.external).collect();
        if !local.is_empty() {
            if let Some(owner) = r.target.owner() {
                let store = &g.services().store;
                let changes: SettingChanges = local
                    .into_iter()
                    .map(|c| (c.store_key(), c.value.clone()))
                    .collect();
                store
                    .settings_write(owner, r.own.clone(), changes)
                    .await
                    .map_err(|e| {
                        if e == StoreError::Conflict {
                            stale()
                        } else {
                            e.into()
                        }
                    })?;
            } else {
                let tier = if r.target.scope == "global" {
                    Tier::State
                } else {
                    Tier::Overlay
                };
                r.config
                    .update_boxed(tier, &mut |value| {
                        for change in &local {
                            change.apply(value);
                        }
                    })
                    .await
                    .map_err(file_error)?;
            }
        }
        let host = &g.services().configuration.settings;
        let mut errors = BTreeMap::new();
        for c in changes.iter().filter(|c| c.external) {
            // `prepare` makes each change from a row of `r.toggles`.
            let Some(row) = r.toggles.iter().find(|row| row.spec.id == c.id) else {
                continue;
            };
            if let Err(e) = host
                .write_external(r.target.settings(r.sources), &row.spec, c.value.clone())
                .await
            {
                if !batch {
                    return Err(e);
                }
                errors.insert(
                    c.id.clone(),
                    e.envelope()["error"]["message"]
                        .as_str()
                        .unwrap_or_default()
                        .to_owned(),
                );
            }
        }
        let after = Resolved::read(g, r.target).await?;
        for old in &r.toggles {
            if after.change_hooks.contains(&old.spec.id)
                && let Some(new) = after.toggles.iter().find(|n| n.spec.id == old.spec.id)
                && old.current().value != new.current().value
                && let Err(e) = host
                    .changed(
                        after.target.settings(after.sources),
                        &new.spec,
                        &old.current().value,
                        &new.current().value,
                    )
                    .await
            {
                errors.insert(
                    new.spec.id.clone(),
                    if new.spec.is_secret {
                        format!("Saved, but the change hook of {} failed.", new.spec.label)
                    } else {
                        format!(
                            "Saved, but the change hook of {} failed: {}",
                            new.spec.label,
                            e.envelope()["error"]["message"]
                                .as_str()
                                .unwrap_or_default(),
                        )
                    },
                );
            }
        }
        Ok((after, errors))
    })
}

fn set<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let supplied = req.body_json().await?;
        let mut body = json!({});
        for key in ["id", "action", "value", "is_locked"] {
            if let Some(value) = req.query_raw(key) {
                body[key] = json!(value);
            }
        }
        if let (Some(fields), Some(target)) = (supplied.as_object(), body.as_object_mut()) {
            target.extend(fields.clone());
        }
        let r = Resolved::read(g, request_target(g, req, &body).await?).await?;
        let edits = prepare(g, &r, &body, false).await?;
        let (after, errors) = write(g, r, &edits, false).await?;
        let id = body["id"].as_str().unwrap_or_default();
        let mut row = after.get(g, id, None).ok_or_else(|| unknown(id))?;
        if let Some(error) = errors.get(id) {
            row["change_error"] = json!(error);
        }
        answer(200, row)
    })
}

fn batch<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        if !validate_setting_value("settings_batch", &body) {
            return Err(failure(400, "Supply a valid settings batch", None));
        }
        let context_id = body["context_session_id"]
            .as_str()
            .map(str::to_owned)
            .or_else(|| req.query_str("context_session_id"));
        let context = context(g, context_id.as_deref(), true).await?;
        let r = Resolved::read(g, request_target(g, req, &body).await?).await?;
        let changes = body["changes"]
            .as_array()
            .ok_or_else(|| failure(400, "Supply a valid settings batch", None))?;
        let mut ids = BTreeSet::new();
        if !changes
            .iter()
            .all(|c| c["id"].as_str().is_some_and(|id| ids.insert(id)))
        {
            return Err(failure(
                400,
                "Supply a revision and a valid batch of distinct setting edits",
                None,
            ));
        }
        if body["revision"] != r.revision {
            return Err(stale());
        }
        let mut edits = Vec::new();
        for change in changes {
            edits.extend(prepare(g, &r, change, true).await?);
        }
        let (after, errors) = write(g, r, &edits, true).await?;
        let channel = body["channel"]
            .as_str()
            .map(str::to_owned)
            .or_else(|| req.query_raw("channel"));
        answer(
            200,
            after.catalog(g, channel.as_deref(), context.as_ref(), &errors),
        )
    })
}

fn preview<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let body = req.body_json().await?;
        if !validate_setting_value("setting_preview", &body) {
            return Err(ApiError::new(
                400,
                "invalid-preview",
                "Supply a slot and a value",
            ));
        }
        let id = path_id(p, "id");
        let invalid = || ApiError::new(400, "invalid-preview", "Supply a slot and a value");
        let slot = body["slot"].as_str().ok_or_else(invalid)?;
        if id == "sound_presets" && !settings::SOUND_SLOTS.contains(&slot) {
            return Err(
                ApiError::new(400, "invalid-preview", format!("Unknown sound: {slot}"))
                    .extra("id", id),
            );
        }
        let played = g
            .services()
            .sessions
            .preview_setting(
                id,
                slot.into(),
                body["value"].as_str().ok_or_else(invalid)?.into(),
            )
            .await?;
        answer(200, json!({"is_played":played}))
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::Project;
    use std::rc::Rc;

    #[test]
    fn effective_builtin_skips_the_extension_catalog() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::{HostSettings, Services, SettingHost},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::cell::Cell;

        #[derive(Default)]
        struct CatalogReads(Cell<usize>);
        impl SettingHost for CatalogReads {
            fn catalog<'a>(&'a self, _: SettingTarget<'a>) -> ApiFuture<'a, HostSettings> {
                self.0.set(self.0.get() + 1);
                Box::pin(async { Ok(HostSettings::default()) })
            }
        }
        let reads = Rc::new(CatalogReads::default());
        let mut services = Services::default();
        services.configuration.settings = reads.clone();
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            services,
        );
        let effective = ready(effective_setting(&gateway, None, "provider_fallback")).unwrap();
        assert_eq!(reads.0.get(), 0);
        let scope = ready(target(&gateway, "global", None)).unwrap();
        let full = ready(Resolved::read(&gateway, scope)).unwrap();
        let fallback = full
            .toggles
            .iter()
            .find(|row| row.spec.id == "provider_fallback")
            .unwrap();
        assert_eq!(effective.as_ref(), Some(&fallback.current().value));
        assert_eq!(reads.0.get(), 1);
    }

    #[test]
    fn settings_target_needs_no_transcript_statistics() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            store::{SessionFacts, Store, StoreFuture},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::{cell::Cell, rc::Rc};

        #[derive(Default)]
        struct ScopeOnly(Cell<usize>);
        impl Store for ScopeOnly {
            fn session_scope(&self, id: String) -> StoreFuture<'_, Option<SessionFacts>> {
                assert_eq!(id, "00000000-0000-0000-0000-00000000000a");
                self.0.set(self.0.get() + 1);
                Box::pin(async { Ok(None) })
            }
        }
        let store = Rc::new(ScopeOnly::default());
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: store.clone(),
                ..Default::default()
            },
        );
        for id in ["bad id", "00000000-0000-0000-0000-00000000000A"] {
            let missing = ready(target(&gateway, "session", Some(id))).unwrap_err();
            assert_eq!(missing.status, 404);
        }
        assert_eq!(store.0.get(), 1);
    }

    #[test]
    fn access_over_a_section_that_is_not_a_map_does_not_panic() {
        let field = &ACCESS[0];
        for mut desired in [
            json!({field.section: true}),
            json!({field.section: []}),
            json!(1),
        ] {
            set_access(&mut desired, field, json!(false));
            assert_eq!(desired[field.section][field.key], json!(false));
        }
    }

    struct RootlessProject;

    impl crate::store::Store for RootlessProject {
        fn project_get(&self, id: String) -> crate::store::StoreFuture<'_, Option<Project>> {
            Box::pin(async move {
                Ok(Some(Project {
                    id,
                    owner_id: "local".into(),
                    name: "No root".into(),
                    color: None,
                    position: 0,
                    created_at: 0,
                    archived_at: None,
                    root: None,
                    session_count: 0,
                }))
            })
        }
    }

    #[test]
    fn project_settings_without_a_root_do_not_panic() {
        use crate::testing::{CountedIds, InlineSpawner, ManualClock, ready};
        let g = Gateway::with_services(
            crate::Config::default(),
            crate::Ports {
                clock: Rc::new(ManualClock::default()),
                random: Rc::new(CountedIds::default()),
                spawner: Rc::new(InlineSpawner),
            },
            crate::ports::Readiness::Ready,
            crate::services::Services {
                store: Rc::new(RootlessProject),
                ..Default::default()
            },
        );
        let mut req = crate::Request::new(
            "GET",
            "/v1/settings?scope=project&target_id=00000000-0000-4000-8000-000000000001",
        );
        req.headers
            .insert("x-vis-protocol", crate::contract_data::PROTOCOL.to_string());
        let answer = ready(g.handle(req));
        assert_eq!(answer.status, 200);
    }
}
