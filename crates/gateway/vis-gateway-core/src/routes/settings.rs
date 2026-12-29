use super::common::*;
use crate::{
    ApiError, Gateway, Method, Param, Params, QueryKey, Request, Response,
    services::{ApiFuture, HostSettings, SettingTarget},
    store::{SettingChanges, SettingOwner, StoreError},
};
use serde::{Serialize, Serializer, de::DeserializeOwned};
use serde_json::{Value, json};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
};
use vis_config::{
    BuiltIn, Config, ConfigError, ConfigSources, SettingGroup, Tier,
    document::{self, Key, Step},
    settings::{
        self, ACCESS, AccessField, AccessRow, Layer, RevisionInput, RevisionTarget, ToggleRow,
        Values,
    },
    validate,
};
use vis_contract::{
    config::Sandbox,
    ids::SessionId,
    nullable::Nullable,
    projects::Project,
    settings::{
        PreviewPlayed, ProjectExtensions, Setting, SettingAction, SettingChange,
        SettingChangeAction, SettingLevel, SettingOverride, SettingPreview, SettingScope,
        SettingSource, SettingType, SettingWrite, Settings, SettingsBatch, SettingsExtension,
        SettingsExtensionOrigin, SettingsExtensionStatus, SettingsGroup, TargetScope,
    },
    turns::TurnFeatures,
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
    pub(super) scope: SettingScope,
    pub(super) id: Option<String>,
    label: String,
    project: Option<(String, String)>,
    provider: Option<String>,
    /// The session of a member. It takes the settings of the machine and its
    /// own saved values. The host reads no file and runs no extension for it.
    pub(crate) is_member: bool,
}

impl Target {
    fn settings(&self, sources: ConfigSources) -> SettingTarget<'_> {
        SettingTarget {
            root: self.root.as_deref(),
            id: self.id.as_deref(),
            scope: self.scope,
            sources,
        }
    }

    pub(super) fn owners(&self) -> Vec<SettingOwner> {
        let mut owners = vec![SettingOwner::Global];
        if let Some((id, _)) = &self.project {
            owners.push(SettingOwner::Project(id.clone()));
        }
        if self.scope == SettingScope::Session
            && let Some(id) = &self.id
        {
            owners.push(SettingOwner::Session(id.clone()));
        }
        owners
    }

    fn identity(&self) -> RevisionTarget<'_> {
        RevisionTarget {
            scope: self.scope,
            target_id: self.id.as_deref(),
            label: &self.label,
            root: self.root.as_deref(),
            project_id: self.project.as_ref().map(|(id, _)| id.as_str()),
        }
    }
    fn lineage(&self) -> Vec<SettingLevel> {
        let level = |scope, target_id, label: &str| SettingLevel {
            scope,
            target_id,
            label: Some(label.into()),
        };
        let mut lineage = vec![level(SettingScope::Global, None, "Machine")];
        if let Some((id, label)) = &self.project {
            lineage.push(level(SettingScope::Project, Some(id.clone()), label));
        }
        if self.scope == SettingScope::Session {
            lineage.push(level(self.scope, self.id.clone(), &self.label));
        }
        lineage
    }
    fn owner(&self) -> Option<SettingOwner> {
        let id = self.id.clone()?;
        (self.scope == SettingScope::Session).then_some(SettingOwner::Session(id))
    }
}

fn setting_error(
    status: u16,
    kind: &'static str,
    message: impl Into<String>,
    id: Option<&str>,
) -> ApiError {
    ApiError::new(status, kind, message).detail(|error| error.id = id.map(Into::into))
}
fn failure(status: u16, message: impl Into<String>, id: Option<&str>) -> ApiError {
    setting_error(status, "invalid-setting", message, id)
}
fn unknown(id: &str) -> ApiError {
    ApiError::new(404, "unknown-setting", "No setting in this scope")
        .detail(|error| error.id = Some(id.into()))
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

pub(super) fn target<'a>(
    g: &'a Gateway,
    scope: SettingScope,
    id: Option<&'a str>,
) -> ApiFuture<'a, Target> {
    resolve_target(g, scope, id, None)
}

/// The project in the folder that the client names.
async fn project_in(
    g: &Gateway,
    request: Option<&Request>,
    folder: &str,
) -> Result<Option<Project>, ApiError> {
    if request.is_some_and(Request::is_remote_host) && valid_uuid(folder) {
        return Err(failure(404, "Settings target not found", None));
    }
    if let Some(request) = request {
        request.check_host_folder(Some(folder)).await?;
    }
    let root = g.services().sessions.canonical_root(folder.into()).await?;
    Ok(g.services().store.project_by_root(None, root).await?)
}

fn resolve_target<'a>(
    g: &'a Gateway,
    scope: SettingScope,
    id: Option<&'a str>,
    request: Option<&'a Request>,
) -> ApiFuture<'a, Target> {
    Box::pin(async move {
        let id = id.map(str::trim).filter(|s| !s.is_empty());
        let mut result = Target {
            scope,
            id: id.map(str::to_owned),
            label: "Global".into(),
            root: None,
            project: None,
            provider: None,
            is_member: false,
        };
        if scope == SettingScope::Global {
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
        let id = id.ok_or_else(|| failure(400, "Settings target not found", None))?;
        let absent = || failure(404, "Settings target not found", None);
        let store = &g.services().store;
        let mut project;
        if scope == SettingScope::Project {
            let known = if valid_uuid(id) {
                store.project_get(id.to_ascii_lowercase()).await?
            } else {
                None
            };
            project = match known {
                Some(project) => Some(project),
                None => project_in(g, request, id).await?,
            };
            project = project.filter(|project| project.owner_id == "local");
            let found = project.as_ref().ok_or_else(absent)?;
            result.id = Some(found.id.clone());
            result.label = found.name.clone();
        } else {
            let found = if valid_uuid(id) {
                store.session_scope(id.to_ascii_lowercase()).await?
            } else {
                None
            }
            .ok_or_else(absent)?;
            result.is_member = found.is_member();
            result.root = found.root.filter(|_| !result.is_member);
            project = if result.is_member {
                None
            } else if let Some(pid) = found.project_id {
                store.project_get(pid).await?
            } else if let Some(root) = &result.root {
                store.project_by_root(None, root.clone()).await?
            } else {
                None
            };
            result.id = Some(found.id);
            result.label = found.title.unwrap_or_else(|| "Global".into());
            result.provider = found.provider;
        }
        if let Some(project) = project {
            result.root = project.root.or(result.root);
            result.project = Some((project.id, project.name));
        }
        Ok(result)
    })
}

/// The scope of the query. Without one it is the machine.
pub(super) fn asked_scope(req: &Request) -> Result<SettingScope, ApiError> {
    let scope = req.query_word(QueryKey::Scope)?;
    Ok(match scope {
        None | Some(TargetScope::Global) => SettingScope::Global,
        Some(TargetScope::Project) => SettingScope::Project,
        Some(TargetScope::Session) => SettingScope::Session,
    })
}

/// The target that a body names. The query has what the body leaves out.
pub(super) fn request_target<'a>(
    g: &'a Gateway,
    req: &'a Request,
    scope: Option<SettingScope>,
    id: Option<&'a str>,
) -> ApiFuture<'a, Target> {
    Box::pin(async move {
        let asked = asked_scope(req)?;
        let scope = scope.unwrap_or(asked);
        if !settings::SCOPES.contains(&scope) {
            let message = "Unknown settings scope";
            return Err(setting_error(400, "invalid-scope", message, None));
        }
        let asked = req.query_str(QueryKey::TargetId);
        resolve_target(g, scope, id.or(asked.as_deref()), Some(req)).await
    })
}

/// Read an effective built-in setting with the same scope rules as the catalog.
pub(crate) async fn effective_setting(
    gateway: &Gateway,
    sid: Option<&str>,
    setting: BuiltIn,
) -> Result<Value, ApiError> {
    let scope = if sid.is_some() {
        SettingScope::Session
    } else {
        SettingScope::Global
    };
    let target = target(gateway, scope, sid).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    Ok(inputs.builtin(&target, setting.spec()))
}

/// What a session asks of the model calls of its turns. A value that nobody chose is absent, so
/// the provider decides.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct ResponseSettings {
    pub reasoning_level: Option<String>,
    pub features: TurnFeatures,
}

impl ResponseSettings {
    /// A broken file can hide that a person turned these off, so no other model answers.
    pub fn unreadable() -> Self {
        let features = TurnFeatures {
            provider_fallback: Some(false),
            vision_fallback_describe: Some(false),
            ..TurnFeatures::default()
        };
        Self {
            features,
            ..Self::default()
        }
    }
}

/// Read all of them once, as the settings route shows them.
pub async fn response_settings(g: &Gateway, sid: &str) -> Result<ResponseSettings, ApiError> {
    fn chosen<T: DeserializeOwned>(row: ToggleRow) -> Option<T> {
        let is_chosen = row.current().source != SettingSource::Default;
        serde_json::from_value(row.into_value())
            .ok()
            .filter(|_| is_chosen)
    }
    // A call without these switches has them on.
    let off = |row: ToggleRow| (row.into_value() == false).then_some(false);
    let target = target(g, SettingScope::Session, Some(sid)).await?;
    let inputs = SettingInputs::read(g, &target).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&target, &project);
    let row = |setting: BuiltIn| {
        let spec = inputs.with_default(&target, Cow::Borrowed(setting.spec()));
        ToggleRow::resolve(spec, &layers, usize::MAX)
    };
    let modes = simplified_modes(g, &inputs, &layers).await?;
    let is_simplified = modes.into_value() != false;
    // With exact levels a session always shows one, so the turn asks for it.
    let effort = row(BuiltIn::ReasoningEffort).into_value();
    let effort = serde_json::from_value(effort).ok();
    Ok(ResponseSettings {
        reasoning_level: chosen(row(BuiltIn::ReasoningLevel)),
        features: TurnFeatures {
            reasoning_effort: effort.filter(|_| !is_simplified),
            codex_fast_mode: chosen(row(BuiltIn::CodexFastMode)),
            refusal_fallback: off(row(BuiltIn::RefusalFallback)),
            provider_fallback: off(row(BuiltIn::ProviderFallback)),
            vision_fallback_describe: off(row(BuiltIn::VisionFallbackDescribe)),
            ..TurnFeatures::default()
        },
    })
}

/// Only the machine sets this, also for a session that does not take the other machine settings.
async fn simplified_modes(
    g: &Gateway,
    inputs: &SettingInputs,
    layers: &[Layer<'_>],
) -> Result<ToggleRow, ApiError> {
    let spec = BuiltIn::SimplifiedThinkingModes.spec();
    if inputs.sources.global {
        return Ok(ToggleRow::resolve(Cow::Borrowed(spec), layers, usize::MAX));
    }
    let global = target(g, SettingScope::Global, None).await?;
    let inputs = SettingInputs::read(g, &global).await?;
    let layers = inputs.layers(&global, &Value::Null);
    Ok(ToggleRow::resolve(Cow::Borrowed(spec), &layers, usize::MAX))
}

/// Resolve routing and footer controls from one read, without loading the host catalog.
pub(super) struct CreationSettings {
    pub routing: Value,
    pub fallback: bool,
    pub controls: BTreeMap<String, Setting>,
}

pub(super) async fn creation_settings(
    g: &Gateway,
    facts: &crate::store::SessionFacts,
) -> Result<CreationSettings, ApiError> {
    let session = &facts.session;
    let scope = Target {
        scope: SettingScope::Session,
        id: Some(session.id.clone()),
        root: facts.root.clone().filter(|_| !facts.is_member()),
        provider: session.model_pref.as_ref().map(|pin| pin.provider.clone()),
        project: None,
        label: String::new(),
        is_member: facts.is_member(),
    };
    let inputs = SettingInputs::read(g, &scope).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&scope, &project);
    let effective = |setting: BuiltIn| {
        ToggleRow::resolve(Cow::Borrowed(setting.spec()), &layers, usize::MAX).into_value()
    };
    let modes = simplified_modes(g, &inputs, &layers).await?;
    let control = |setting: BuiltIn| {
        let spec = inputs.with_default(&scope, Cow::Borrowed(setting.spec()));
        let row = ToggleRow::resolve(spec, &layers, layers.len().saturating_sub(1));
        (setting, row.wire(SettingScope::Session))
    };
    let mut controls = vec![(
        BuiltIn::SimplifiedThinkingModes,
        modes.wire(SettingScope::Global),
    )];
    controls.extend(
        [
            BuiltIn::ReasoningLevel,
            BuiltIn::ReasoningEffort,
            BuiltIn::CodexFastMode,
        ]
        .map(control),
    );
    let controls = controls.into_iter();
    Ok(CreationSettings {
        routing: effective(BuiltIn::ModelRouting),
        fallback: effective(BuiltIn::ProviderFallback) != false,
        controls: controls
            .map(|(setting, row)| (setting.wire().to_owned(), row))
            .collect(),
    })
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
    let target = target(gateway, SettingScope::Session, Some(sid)).await?;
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
            let id = spec.id.clone();
            let spec = inputs.with_default(&target, Cow::Owned(spec));
            (id, ToggleRow::resolve(spec, &layers, own).into_value())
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
    let target = target(gateway, SettingScope::Global, None).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    let project = inputs.config.project_raw();
    let layers = inputs.layers(&target, &project);
    Ok(specs
        .iter()
        .map(|spec| {
            let row = ToggleRow::resolve(Cow::Owned(spec.clone()), &layers, usize::MAX);
            (spec.id.clone(), row.into_value())
        })
        .collect())
}

/// Built-in specs first, then app specs, then host specs. An id takes its first spec.
fn catalog_specs(
    apps: Vec<vis_config::SettingSpec>,
    host: Vec<vis_config::SettingSpec>,
) -> Vec<Cow<'static, vis_config::SettingSpec>> {
    let mut specs: Vec<_> = settings::builtins().iter().map(Cow::Borrowed).collect();
    for spec in apps.into_iter().chain(host) {
        if specs.iter().all(|known| known.id != spec.id) {
            specs.push(Cow::Owned(spec));
        }
    }
    specs
}

struct SettingInputs {
    config: Config,
    sources: ConfigSources,
    session: Option<Values>,
}

impl SettingInputs {
    async fn read(g: &Gateway, target: &Target) -> Result<Self, ApiError> {
        let service = &g.services().configuration;
        let mut paths = service.paths.clone();
        if target.scope != SettingScope::Global {
            paths.root.clone_from(&target.root);
        }
        let store = &g.services().store;
        let session = if target.scope == SettingScope::Session {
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
            session,
        })
    }

    fn builtin(&self, target: &Target, spec: &'static vis_config::SettingSpec) -> Value {
        let project = self.config.project_raw();
        let layers = self.layers(target, &project);
        let spec = self.with_default(target, Cow::Borrowed(spec));
        ToggleRow::resolve(spec, &layers, usize::MAX).into_value()
    }

    fn refresh_secrets(&self, g: &Gateway, target: &Target) {
        // A member never changes the state of the whole gateway.
        if target.is_member {
            return;
        }
        // Redaction is global. Recheck the jail for each session on next use.
        g.set_secrets_redact(crate::secrets::redact_setting(&self.config.global_raw()));
        g.secrets().lock().reset();
    }

    fn layers<'a>(&'a self, target: &Target, project: &'a Value) -> Vec<Layer<'a>> {
        settings::layers(
            &self.config,
            target.root.as_ref().map(|_| project),
            self.session.as_ref(),
        )
    }

    fn with_default(
        &self,
        target: &Target,
        mut spec: Cow<'static, vis_config::SettingSpec>,
    ) -> Cow<'static, vis_config::SettingSpec> {
        let request_level = match spec.built_in() {
            Some(BuiltIn::ReasoningLevel) => true,
            Some(BuiltIn::ReasoningEffort) => false,
            _ => return spec,
        };
        let [level, effort] = self.config.reasoning_defaults(target.provider.as_deref());
        let choice = if request_level { level } else { effort };
        if target.scope == SettingScope::Session
            && let Some(choice) = &choice
            && spec
                .choices
                .as_ref()
                .is_some_and(|choices| choices.contains(choice))
        {
            spec.to_mut().default = choice.as_str().into();
        }
        spec
    }
}

/// Read only a public, built-in scalar in the worker's own session.
pub async fn session_setting(gateway: &Gateway, sid: &str, key: &str) -> Result<Value, ApiError> {
    let missing = || {
        ApiError::new(
            404,
            "unknown-setting",
            "No public session setting has this ID.",
        )
    };
    let spec = settings::builtins()
        .iter()
        .find(|spec| {
            spec.id == key
                && !spec.is_secret
                && !spec.is_external
                && spec.kind != SettingType::Object
        })
        .ok_or_else(missing)?;
    let target = target(gateway, SettingScope::Session, Some(sid)).await?;
    let inputs = SettingInputs::read(gateway, &target).await?;
    inputs.refresh_secrets(gateway, &target);
    let value = inputs.builtin(&target, spec);
    if value.is_array() || value.is_object() {
        return Err(missing());
    }
    Ok(value)
}

/// The resolved values of the host settings of a session whose IDs start with
/// `prefix`, such as the skill switches.
pub(crate) async fn session_values(
    gateway: &Gateway,
    sid: &str,
    prefix: &str,
) -> Result<BTreeMap<String, Value>, ApiError> {
    let target = target(gateway, SettingScope::Session, Some(sid)).await?;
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
    extension_sections: Vec<SettingsExtension>,
    access: Vec<AccessRow>,
    agent: Setting,
    machine: Setting,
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
                session,
            } = &inputs;
            inputs.refresh_secrets(g, &target);
            let own = session.clone().unwrap_or_default();
            let project = config.project_raw();
            let access_layers = inputs.layers(&target, &project);
            let host = if target.is_member {
                HostSettings::default()
            } else {
                let settings = &g.services().configuration.settings;
                settings.catalog(target.settings(*sources)).await?
            };
            let own_index = access_layers
                .iter()
                .rposition(|l| l.scope == target.scope)
                .unwrap_or(usize::MAX);
            // The only project tier that supplies an own value.
            let overlay = Layer {
                scope: SettingScope::Project,
                raw: target
                    .root
                    .as_ref()
                    .map_or(&Value::Null, |_| config.layer(Tier::Overlay)),
                stored: None,
            };
            let specs = catalog_specs(g.views().app_settings(), host.specs).into_iter();
            let toggles: Vec<_> = specs
                .map(|spec| {
                    let spec = inputs.with_default(&target, spec);
                    if spec.is_external {
                        // The owner supplies the only saved value for this setting.
                        let layer = Layer {
                            scope: SettingScope::Project,
                            raw: &Value::Null,
                            stored: Some(&host.external),
                        };
                        let own = if target.scope == SettingScope::Project {
                            0
                        } else {
                            usize::MAX
                        };
                        return ToggleRow::resolve(spec, &[layer], own);
                    }
                    if target.scope == SettingScope::Project {
                        // A project without a session root has no project files.
                        let inherited = access_layers.get(..3).filter(|_| target.root.is_some());
                        let inherited = inherited.unwrap_or(&access_layers);
                        ToggleRow::resolve_project(spec, &access_layers, inherited, overlay)
                    } else {
                        ToggleRow::resolve(spec, &access_layers, own_index)
                    }
                })
                .collect();
            let access = ACCESS.map(|field| {
                let row = AccessRow::resolve(field, &access_layers, own_index);
                if target.scope == SettingScope::Project {
                    row.with_overlay(overlay)
                } else {
                    row
                }
            });
            let agent = settings::agent_name(config);
            let machine = settings::machine_name(config);
            let global = target.scope == SettingScope::Global;
            let name = |value: &'_ Nullable<Value>| {
                let value = value.value().filter(|_| global);
                value.and_then(Value::as_str).map(str::to_owned)
            };
            let revision = settings::revision(
                RevisionInput {
                    scope: target.scope,
                    target: target.identity(),
                    toggles: &toggles,
                    access: &access,
                    agent: name(&agent.value).as_deref(),
                    machine: name(&machine.own_value).as_deref(),
                },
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
                access: access.into(),
                agent,
                machine,
                revision,
                own,
            })
        })
    }

    fn get(&self, id: &str, context: Option<&Self>) -> Option<Setting> {
        if let Some(row) = self.access.iter().find(|r| r.field.id == id) {
            return Some(row.wire(self.target.scope));
        }
        if self.target.scope == SettingScope::Global {
            let names = [&self.agent, &self.machine];
            if let Some(row) = names.into_iter().find(|row| row.id == id) {
                return Some(row.clone());
            }
        }
        let row = self
            .toggles
            .iter()
            .find(|r| r.spec.id == id && r.spec.allows(self.target.scope))?;
        Some(self.toggle_wire(row, context))
    }

    fn related(&self, context: &Self) -> bool {
        let same = |a: &Option<(String, String)>, b: &Option<(String, String)>| {
            a.as_ref().map(|p| &p.0) == b.as_ref().map(|p| &p.0)
        };
        match self.target.scope {
            SettingScope::Global => true,
            SettingScope::Project => same(&self.target.project, &context.target.project),
            SettingScope::Group | SettingScope::Session => false,
        }
    }

    fn toggle_wire(&self, row: &ToggleRow, context: Option<&Self>) -> Setting {
        let mut wire = row.wire(self.target.scope);
        if let Some(other) = context
            .filter(|c| self.related(c))
            .and_then(|c| c.toggles.iter().find(|r| r.spec.id == row.spec.id))
        {
            let v = other.current();
            let closer = settings::SCOPES.into_iter().rev();
            let mut closer = closer.take_while(|scope| *scope != self.target.scope);
            if let Some(scope) = closer.find(|scope| v.source == (*scope).into()) {
                let mut decided = SettingOverride::new(scope);
                if row.spec.kind == SettingType::Boolean {
                    decided.enabled = Some(v.is_on());
                } else if !row.spec.is_secret {
                    decided.value = Nullable::Value(v.value.clone());
                }
                wire.overridden_by = Some(decided);
            }
        }
        wire
    }

    fn catalog(
        &self,
        channel: Option<&str>,
        context: Option<&Self>,
        errors: &BTreeMap<String, String>,
    ) -> Settings {
        let scope = self.target.scope;
        let global = scope == SettingScope::Global;
        let lineage = self.target.lineage();
        let mut sections: Vec<_> = self.extension_sections.iter().collect();
        let is_extension = |row: &ToggleRow| sections.iter().any(|s| s.name == row.spec.owner);
        let is = |row: &ToggleRow, setting| row.spec.built_in() == Some(setting);
        let simplified = !self
            .toggles
            .iter()
            .any(|r| is(r, BuiltIn::SimplifiedThinkingModes) && r.current().value == false);
        let other = if simplified {
            BuiltIn::ReasoningEffort
        } else {
            BuiltIn::ReasoningLevel
        };
        let mut by_group: Vec<(Option<SettingGroup>, Setting)> = Vec::new();
        let mut by_source: BTreeMap<&str, Vec<Setting>> = BTreeMap::new();
        let mut by_extension: BTreeMap<String, Vec<Setting>> = BTreeMap::new();
        for row in &self.toggles {
            let spec = &row.spec;
            if is(row, other) || (!spec.is_settings && scope != SettingScope::Project) {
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
                let mut wider = lineage.iter().rev().filter(|l| l.scope != scope);
                let Some(layer) = wider.find(|l| spec.allows(l.scope)) else {
                    continue;
                };
                Some(layer)
            };
            let mut wire = self.toggle_wire(row, context);
            wire.decided_in = decided.cloned();
            wire.change_error = errors.get(&spec.id).cloned();
            if !extension && let Some(source) = self.skill_sources.get(&spec.id) {
                by_source.entry(source).or_default().push(wire);
                continue;
            }
            if extension {
                let rows = by_extension.entry(spec.owner.clone());
                rows.or_default().push(wire);
            } else {
                by_group.push((spec.group, wire));
            }
        }
        let mut take = |group| {
            let rows = by_group.extract_if(.., |(of, _)| *of == group);
            rows.map(|(_, row)| row).collect::<Vec<_>>()
        };
        let mut groups = Vec::new();
        let mut general = Vec::new();
        for group in [
            SettingGroup::Session,
            SettingGroup::Apps,
            SettingGroup::Sounds,
            SettingGroup::Voice,
        ] {
            general.extend(take(Some(group)));
        }
        section(&mut groups, "general", "General", general);
        section(
            &mut groups,
            "providers",
            "Providers",
            take(Some(SettingGroup::Provider)),
        );
        let mut access: Vec<_> = self
            .access
            .iter()
            .map(|r| r.wire(self.target.scope))
            .collect();
        access.extend(take(Some(SettingGroup::Sandbox)));
        section(&mut groups, "permissions", "Permissions", access);
        for (source, rows) in by_source {
            section(&mut groups, &format!("skills:{source}"), source, rows);
        }
        for (group, key, title) in [
            (Some(SettingGroup::Engines), "engines", "Engines"),
            (None, "other", "Other"),
            (Some(SettingGroup::Skills), "skills", "Skills"),
        ] {
            section(&mut groups, key, title, take(group));
        }
        sections.sort_by_key(|section| &section.name);
        for extension in sections {
            let name = &extension.name;
            let rows = by_extension.remove(name).unwrap_or_default();
            let is_whole =
                extension.status == SettingsExtensionStatus::Loaded && extension.error.is_none();
            if !rows.is_empty() || !is_whole {
                groups.push(SettingsGroup {
                    extension: Some(extension.clone()),
                    ..SettingsGroup::new(format!("extension:{name}"), name.clone(), nest(&rows))
                });
            }
        }
        let mut out = Settings {
            label: Some(self.target.label.clone()),
            lineage: Some(lineage),
            ..Settings::new(scope, self.target.id.clone(), self.revision.clone(), groups)
        };
        if global
            && let Some(context) = context
            && let Some((pid, label)) = &context.target.project
        {
            let mut names: Vec<_> = context
                .extension_sections
                .iter()
                .filter(|s| s.origin == SettingsExtensionOrigin::Project)
                .map(|s| s.name.clone())
                .collect();
            names.sort();
            if !names.is_empty() {
                out.project_extensions = Some(ProjectExtensions {
                    label: Some(label.clone()),
                    ..ProjectExtensions::new(pid.clone(), names.len() as u64, names)
                });
            }
        }
        out
    }
}

fn section(groups: &mut Vec<SettingsGroup>, id: &str, title: &str, rows: Vec<Setting>) {
    if !rows.is_empty() {
        groups.push(SettingsGroup::new(id.into(), title.into(), nest(&rows)));
    }
}

fn nest(rows: &[Setting]) -> Vec<Setting> {
    fn add(i: usize, rows: &[Setting], seen: &mut BTreeSet<usize>) -> Option<Setting> {
        if !seen.insert(i) {
            return None;
        }
        let mut row = rows.get(i)?.clone();
        let children: Vec<_> = rows
            .iter()
            .enumerate()
            .filter(|(_, r)| r.parent.as_ref() == Some(&row.id))
            .filter_map(|(j, _)| add(j, rows, seen))
            .collect();
        row.children = Some(children).filter(|children| !children.is_empty());
        Some(row)
    }
    let mut seen = BTreeSet::new();
    let is_child = |row: &Setting| rows.iter().any(|p| row.parent.as_ref() == Some(&p.id));
    let roots = rows.iter().enumerate().filter(|(_, row)| !is_child(row));
    roots
        .chain(rows.iter().enumerate())
        .filter_map(|(i, _)| add(i, rows, &mut seen))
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
        match target(g, SettingScope::Session, id).await {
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
    let context = context(
        g,
        req.query_str(QueryKey::ContextSessionId).as_deref(),
        false,
    )
    .await?;
    let global_scope =
        req.query_str(QueryKey::TargetId).is_none() && asked_scope(req)? == SettingScope::Global;
    let global = if global_ids.is_some() || (ids.is_some() && global_scope) {
        let t = target(g, SettingScope::Global, None).await?;
        Some(Resolved::read(g, t).await?)
    } else {
        None
    };
    let scoped = if ids.is_some() && !global_scope {
        Some(
            async {
                let t = request_target(g, req, None, None).await?;
                Resolved::read(g, t).await
            }
            .await,
        )
    } else {
        None
    };
    let items = keys
        .into_iter()
        .map(|(id, is_global)| {
            let resolved = if is_global || global_scope {
                Ok(global.as_ref())
            } else {
                scoped.as_ref().map(Result::as_ref).transpose()
            };
            let item = if settings::setting_id(id) {
                resolved.map_err(ApiError::clone).and_then(|row| {
                    row.and_then(|row| row.get(id, context.as_ref()))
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
                Ok(setting) => SettingItem::Found {
                    setting: Box::new(setting),
                },
                Err(error) => SettingItem::Refused {
                    status: error.status,
                    error,
                },
            };
            (id.to_owned(), row)
        })
        .collect();
    answer(200, SettingItems { items })
}

/// The settings that a client asked for by id: `gateway.json` `settings_items`.
#[derive(Serialize)]
struct SettingItems {
    items: BTreeMap<String, SettingItem>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum SettingItem {
    Found {
        setting: Box<Setting>,
    },
    Refused {
        status: u16,
        #[serde(serialize_with = "error_body")]
        error: ApiError,
    },
}

fn error_body<S: Serializer>(error: &ApiError, out: S) -> Result<S::Ok, S::Error> {
    error.body().serialize(out)
}

fn list<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let ids = req.query_raw(QueryKey::Ids);
        let global_ids = req.query_raw(QueryKey::GlobalIds);
        if ids.is_some() || global_ids.is_some() {
            return read_items(g, req, ids.as_deref(), global_ids.as_deref()).await;
        }
        let context = context(
            g,
            req.query_str(QueryKey::ContextSessionId).as_deref(),
            false,
        )
        .await?;
        let r = Resolved::read(g, request_target(g, req, None, None).await?).await?;
        answer(
            200,
            r.catalog(
                req.query_raw(QueryKey::Channel).as_deref(),
                context.as_ref(),
                &BTreeMap::new(),
            ),
        )
    })
}

/// Where a change goes in a configuration file.
#[derive(Debug)]
enum Place {
    Name(Key),
    Access(AccessField),
    Toggle,
}

#[derive(Debug)]
struct Change {
    id: String,
    place: Place,
    value: Option<Value>,
    external: bool,
}
impl Change {
    fn setting(id: &str, place: Place, value: Option<Value>) -> Self {
        Self {
            id: id.into(),
            place,
            value,
            external: false,
        }
    }
    /// Change `raw`, the configuration of the person.
    fn apply(&self, raw: &mut Value) {
        let path: &[Step<'_>] = match self.place {
            Place::Name(key) => &[key.into()],
            Place::Access(field) => &[field.section.into(), field.key.into()],
            Place::Toggle => &[Key::Toggles.into(), self.id.as_str().into()],
        };
        if let Some(value) = &self.value {
            document::put(raw, path, value.clone());
        } else {
            document::remove(raw, path);
        }
    }
    fn store_key(&self) -> String {
        match self.place {
            Place::Name(key) => key.wire().into(),
            Place::Access(field) => field.store_key(),
            Place::Toggle => self.id.clone(),
        }
    }
}

/// One change of a setting, from a write or from a batch.
#[derive(Clone, Copy)]
struct Edit<'a> {
    id: &'a str,
    action: SettingAction,
    /// Null when the client sent none.
    value: &'a Value,
    is_locked: Option<bool>,
}

impl<'a> From<&'a SettingWrite> for Edit<'a> {
    fn from(write: &'a SettingWrite) -> Self {
        Self {
            id: &write.id,
            action: write.action,
            value: write.value.value().unwrap_or(&Value::Null),
            is_locked: write.is_locked,
        }
    }
}

impl<'a> From<&'a SettingChange> for Edit<'a> {
    fn from(change: &'a SettingChange) -> Self {
        Self {
            id: &change.id,
            action: match change.action {
                SettingChangeAction::Value => SettingAction::Value,
                SettingChangeAction::Inherit => SettingAction::Inherit,
            },
            value: change.value.value().unwrap_or(&Value::Null),
            is_locked: None,
        }
    }
}

fn explicit_name(
    r: &Resolved,
    key: Key,
    edit: Edit<'_>,
    batch: bool,
) -> Result<Vec<Change>, ApiError> {
    let Edit { action, value, .. } = edit;
    let id = key.wire();
    let agent = key == Key::AgentName;
    let label = if agent { "Agent name" } else { "Machine name" };
    let bound = if agent { 80 } else { 64 };
    if r.target.scope != SettingScope::Global {
        return Err(if batch {
            failure(400, format!("{label} belongs to the machine"), Some(id))
        } else {
            ApiError::new(400, "invalid-setting-scope", format!("{label} is global"))
        });
    }
    let inherits = action == SettingAction::Inherit;
    if action != SettingAction::Value && !(inherits && (!agent || batch)) {
        let message = if agent {
            "Agent name takes the value action."
        } else {
            "Machine name takes the value action or the inherit action."
        };
        return Err(ApiError::new(400, "invalid-setting-action", message));
    }
    let locked = edit.is_locked.filter(|_| agent && !batch);
    if agent
        && let Some(reason) = &r.agent.lock_reason
        && (locked.is_none() || reason == settings::AGENT_ENV_LOCK)
    {
        return Err(if batch {
            setting_error(409, "setting-locked", reason, Some(id))
        } else {
            ApiError::new(409, "setting-locked", reason).detail(|error| error.id = Some(id.into()))
        });
    }
    let empty = inherits
        || (!agent
            && ((!batch && value.is_null())
                || value.as_str().is_some_and(|s| s.trim().is_empty())));
    let selected = if empty {
        None
    } else if let Some(name) = value
        .as_str()
        .and_then(|name| settings::valid_name(key, name))
    {
        Some(name.into())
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
            ApiError::new(400, "invalid-setting-value", message)
                .detail(|error| error.id = Some(id.into()))
        });
    };
    let name = Change::setting(id, Place::Name(key), selected);
    let lock = locked.map(|locked| {
        let place = Place::Name(Key::AgentNameLocked);
        Change::setting(id, place, Some(locked.into()))
    });
    Ok([name].into_iter().chain(lock).collect())
}

fn prepare<'a>(
    g: &'a Gateway,
    r: &'a Resolved,
    edit: Edit<'a>,
    batch: bool,
) -> ApiFuture<'a, Vec<Change>> {
    Box::pin(async move {
        let Edit {
            id, action, value, ..
        } = edit;
        if let Some(key @ (Key::AgentName | Key::MachineName)) = Key::from_wire(id) {
            return explicit_name(r, key, edit, batch);
        }
        let host = &g.services().configuration.settings;
        let selected;
        let mut change;
        if let Some(field) = ACCESS.iter().find(|f| f.id == id) {
            selected = match action {
                SettingAction::Inherit => None,
                SettingAction::Value if !value.is_null() => Some(value.clone()),
                SettingAction::Value => {
                    return Err(failure(
                        400,
                        "Use inherit instead of null",
                        if batch { Some(id) } else { None },
                    ));
                }
                SettingAction::Toggle | SettingAction::Cycle => {
                    return Err(failure(400, "Access settings take value or inherit", None));
                }
            };
            change = Change::setting(id, Place::Access(*field), selected);
        } else {
            let get = || r.toggles.iter().find(|r| r.spec.id == id);
            let row = if batch {
                get()
                    .filter(|t| t.spec.allows(r.target.scope))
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
                if !row.spec.allows(r.target.scope) {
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
                SettingAction::Toggle if row.spec.kind == SettingType::Boolean => {
                    Some(json!(!row.current().is_on()))
                }
                SettingAction::Cycle if row.spec.kind == SettingType::Enum => {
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
                SettingAction::Value => {
                    if row.spec.kind == SettingType::Object
                        && let Some(problem) = row.spec.object_problem(value)
                    {
                        return Err(failure(400, problem, Some(id)));
                    }
                    let chosen = row.spec.coerce(value).map(Cow::into_owned);
                    if let Some(v) = &chosen {
                        host.check_value(id, v).await?;
                    }
                    chosen
                }
                SettingAction::Inherit | SettingAction::Toggle | SettingAction::Cycle => None,
            };
            if action != SettingAction::Inherit && selected.is_none() {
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
            change = Change::setting(id, Place::Toggle, selected);
            change.external = row.spec.is_external && r.target.scope == SettingScope::Project;
        }
        Ok(vec![change])
    })
}

/// A config file can hold a section that is not a map, such as `jail: true`. Then
/// replace it, as `Change::apply` does: validation sees the result.
fn set_access(desired: &mut Value, field: AccessField, value: Value) {
    document::put(desired, &[field.section.into(), field.key.into()], value);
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
            .filter_map(|c| Some((c, r.access.iter().find(|row| row.field.id == c.id)?)))
            .filter(|(c, _)| batch || c.value.is_some())
            .collect();
        if access.is_empty() {
            return Ok(());
        }
        let mut desired = r.config.global_raw();
        for row in &r.access {
            let current = row.current();
            // Missing keys stay missing: an empty object is not a valid value of every nested schema.
            if current.source != SettingSource::Default {
                set_access(&mut desired, row.field, current.value.clone());
            }
        }
        for (change, row) in &access {
            let current = row.current();
            if change.value.is_some() || current.inherited_source == SettingSource::Default {
                change.apply(&mut desired);
            } else {
                set_access(&mut desired, row.field, current.inherited.clone());
            }
        }
        checked_access(g, r, &desired).await.map_err(|mut error| {
            if batch {
                let ids = access.iter().map(|(change, _)| change.id.clone());
                let fields = ids.map(|id| (id, error.message().to_owned())).collect();
                error = error.detail(|error| error.field_errors = Some(fields));
            }
            error
        })
    })
}

async fn checked_access(g: &Gateway, r: &Resolved, desired: &Value) -> Result<(), ApiError> {
    let invalid = || failure(400, "Invalid access configuration", None);
    validate(desired).map_err(|_| invalid())?;
    if r.target.scope != SettingScope::Project {
        return Ok(());
    }
    let root = r.target.root.as_ref();
    let root = root.ok_or_else(|| file_error(ConfigError::NoRoot))?;
    let host = r.config.host_sandbox().map_err(file_error)?;
    let desired = Sandbox::read(desired).map_err(|_| invalid())?;
    let settings = &g.services().configuration.settings;
    settings.check_access(root, &host, &desired).await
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
                let tier = if r.target.scope == SettingScope::Global {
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
                errors.insert(c.id.clone(), e.message().to_owned());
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
                            e.message(),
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
        let body: SettingWrite = req.body().await?;
        let target = request_target(g, req, body.scope, body.target_id.as_deref());
        let r = Resolved::read(g, target.await?).await?;
        let changes = prepare(g, &r, Edit::from(&body), false).await?;
        let (after, mut errors) = write(g, r, &changes, false).await?;
        let id = body.id.as_str();
        let mut row = after.get(id, None).ok_or_else(|| unknown(id))?;
        row.change_error = errors.remove(id);
        answer(200, row)
    })
}

fn batch<'a>(g: &'a Gateway, req: &'a Request, _: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let form: SettingsBatch = req.body().await?;
        if !(1..=256).contains(&form.changes.len()) {
            return Err(failure(400, "Send 1 to 256 setting changes", None));
        }
        let asked = req.query_str(QueryKey::ContextSessionId);
        let named = form.context_session_id.as_ref().map(SessionId::as_str);
        let context = context(g, named.or(asked.as_deref()), true).await?;
        let target = request_target(g, req, Some(form.scope), form.target_id.as_deref());
        let r = Resolved::read(g, target.await?).await?;
        let mut ids = BTreeSet::new();
        if !form.changes.iter().all(|edit| ids.insert(&edit.id)) {
            return Err(failure(
                400,
                "Supply a revision and a valid batch of distinct setting edits",
                None,
            ));
        }
        if form.revision != r.revision {
            return Err(stale());
        }
        let mut edits = Vec::new();
        for edit in &form.changes {
            edits.extend(prepare(g, &r, Edit::from(edit), true).await?);
        }
        let (after, errors) = write(g, r, &edits, true).await?;
        let channel = form
            .channel
            .or_else(|| req.query_raw(QueryKey::Channel).map(Cow::into_owned));
        answer(
            200,
            after.catalog(channel.as_deref(), context.as_ref(), &errors),
        )
    })
}

fn preview<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let SettingPreview { slot, value } = req.body().await?;
        let id = path_id(p, Param::Id);
        if id == BuiltIn::SoundPresets.wire() && !settings::SOUND_SLOTS.contains(&slot.as_str()) {
            return Err(
                ApiError::new(400, "invalid-preview", format!("Unknown sound: {slot}"))
                    .detail(|error| error.id = Some(id)),
            );
        }
        let sessions = &g.services().sessions;
        let played = sessions.preview_setting(id, slot, value).await?;
        answer(200, PreviewPlayed { is_played: played })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::Project;
    use std::sync::Arc;

    #[test]
    fn effective_builtin_skips_the_extension_catalog() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::{HostSettings, Services, SettingHost},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::sync::atomic::{AtomicUsize, Ordering};

        #[derive(Default)]
        struct CatalogReads(AtomicUsize);
        impl SettingHost for CatalogReads {
            fn catalog<'a>(&'a self, _: SettingTarget<'a>) -> ApiFuture<'a, HostSettings> {
                self.0.fetch_add(1, Ordering::SeqCst);
                Box::pin(async { Ok(HostSettings::default()) })
            }
        }
        let reads = Arc::new(CatalogReads::default());
        let mut services = Services::default();
        services.configuration.settings = reads.clone();
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            services,
        );
        let effective =
            ready(effective_setting(&gateway, None, BuiltIn::ProviderFallback)).unwrap();
        assert_eq!(reads.0.load(Ordering::SeqCst), 0);
        let scope = ready(target(&gateway, SettingScope::Global, None)).unwrap();
        let full = ready(Resolved::read(&gateway, scope)).unwrap();
        let fallback = full
            .toggles
            .iter()
            .find(|row| row.spec.id == "provider_fallback")
            .unwrap();
        assert_eq!(effective, fallback.current().value);
        assert_eq!(reads.0.load(Ordering::SeqCst), 1);
    }

    /// The page dropped such settings without a word.
    #[test]
    fn the_page_shows_an_extension_that_lost_a_setting() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::{HostSettings, Services, SettingHost},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };

        struct Host;
        impl SettingHost for Host {
            fn catalog<'a>(&'a self, _: SettingTarget<'a>) -> ApiFuture<'a, HostSettings> {
                let row = json!({"id":"mode","label":"Mode","default":false,"group":"sounds"});
                let section = |name: &str, error: Option<&str>| SettingsExtension {
                    error: error.map(str::to_owned),
                    ..SettingsExtension::new(
                        name.into(),
                        SettingsExtensionOrigin::Global,
                        SettingsExtensionStatus::Loaded,
                    )
                };
                let host = HostSettings {
                    specs: vec![vis_config::SettingSpec::extension(&row, "whole", false).unwrap()],
                    sections: vec![
                        section("lost", Some("It lost one.")),
                        section("whole", None),
                    ],
                    ..HostSettings::default()
                };
                Box::pin(async { Ok(host) })
            }
        }
        let mut services = Services::default();
        services.configuration.settings = Arc::new(Host);
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            services,
        );
        let scope = ready(target(&gateway, SettingScope::Global, None)).unwrap();
        let page =
            ready(Resolved::read(&gateway, scope))
                .unwrap()
                .catalog(None, None, &BTreeMap::new());
        let of_extensions: Vec<_> = page
            .groups
            .iter()
            .filter(|group| group.extension.is_some())
            .map(|group| (group.id.as_str(), group.toggles.len()))
            .collect();
        assert_eq!(
            of_extensions,
            [("extension:lost", 0), ("extension:whole", 1)]
        );
    }

    #[test]
    fn settings_target_needs_no_transcript_statistics() {
        use crate::{
            Config, Ports,
            ports::Readiness,
            services::Services,
            store::{SessionScope, Store, StoreFuture},
            testing::{CountedIds, InlineSpawner, ManualClock, ready},
        };
        use std::sync::{
            Arc,
            atomic::{AtomicUsize, Ordering},
        };

        #[derive(Default)]
        struct ScopeOnly(AtomicUsize);
        impl Store for ScopeOnly {
            fn session_scope(&self, id: String) -> StoreFuture<'_, Option<SessionScope>> {
                assert_eq!(id, "00000000-0000-0000-0000-00000000000a");
                self.0.fetch_add(1, Ordering::SeqCst);
                Box::pin(async { Ok(None) })
            }
        }
        let store = Arc::new(ScopeOnly::default());
        let gateway = Gateway::with_services(
            Config::default(),
            Ports {
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            Readiness::Ready,
            Services {
                store: store.clone(),
                ..Default::default()
            },
        );
        for id in ["bad id", "00000000-0000-0000-0000-00000000000A"] {
            let missing = ready(target(&gateway, SettingScope::Session, Some(id))).unwrap_err();
            assert_eq!(missing.status, 404);
        }
        assert_eq!(store.0.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn access_over_a_section_that_is_not_a_map_does_not_panic() {
        let field = ACCESS[0];
        for mut desired in [
            json!({"filesystem": true}),
            json!({"filesystem": []}),
            json!(1),
        ] {
            set_access(&mut desired, field, json!(false));
            assert_eq!(desired, json!({"filesystem": {"roots": false}}));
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
                clock: Arc::new(ManualClock::default()),
                random: Arc::new(CountedIds::default()),
                spawner: Arc::new(InlineSpawner),
            },
            crate::ports::Readiness::Ready,
            crate::services::Services {
                store: Arc::new(RootlessProject),
                ..Default::default()
            },
        );
        let mut req = crate::Request::new(
            "GET",
            "/v1/settings?scope=project&target_id=00000000-0000-4000-8000-000000000001",
        );
        req.headers.insert(
            crate::Header::Protocol,
            crate::contract_data::PROTOCOL.to_string(),
        );
        let answer = ready(g.handle(req));
        assert_eq!(answer.status, 200);
    }
}
