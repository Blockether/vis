use crate::store::NativeStore;
use serde::{Deserialize, Deserializer, Serialize, de::DeserializeOwned};
use serde_json::{Map, Value, json};
use std::{borrow::Cow, collections::BTreeMap, io, path::PathBuf, sync::Arc};

const REMOVED: &str = "removed_providers";
use vis_config::{Config, ConfigError, ConfigSources, Tier};
use vis_contract::{
    config::NetworkTimeouts,
    foreign::{self, trimmed, word},
};
use vis_engine::driver::Run;
use vis_gateway_core::{
    ApiError,
    services::{ApiFuture, Configuration, Routing},
    store::{ModelPin, SessionFacts, Store as _},
};
use vis_llm::native::accounts::{self, AccountEntry, AccountOrder};
use vis_llm::native::{
    ConfigChange, ConfiguredModel, ConfiguredProvider, HostHooks, ModelOptions, NativeOptions,
    NativeProviders, OAuthClient, ProviderConfig, native_providers_with_http,
};
use vis_llm::{Observer, TagsOwned};
use vis_llm_providers::ports::HttpPort;

#[cfg(any(
    all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "aarch64", target_arch = "x86_64")
    ),
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]
pub(super) mod project;

pub(super) async fn start(
    mut config: Configuration,
    store: Arc<NativeStore>,
    http: Arc<dyn HttpPort>,
    owned_stdio: bool,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Arc<super::runtime::Installed>,
) -> io::Result<NativeProviders> {
    // Provider keys and key commands are machine configuration, never project input.
    let root = config.paths.root.take();
    let hooks = Arc::new(Hooks {
        config,
        owned_root: root.filter(|_| owned_stdio),
        store,
        #[cfg(any(
            all(
                any(target_os = "macos", target_os = "linux"),
                any(target_arch = "aarch64", target_arch = "x86_64")
            ),
            all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
        ))]
        runtime,
    });
    let home = PathBuf::from(&hooks.config.paths.home);
    // Old files stay in place on failure; the next start tries again.
    let _ = vis_llm::native::migrate_auth(
        &home,
        nonblank_env("VIS_COPILOT_ENTERPRISE_DOMAIN").as_deref(),
    )
    .await;
    let config = hooks.read().await.map_err(io::Error::other)?;
    let providers = hooks
        .provider_config(&config)
        .await
        .map_err(io::Error::other)?;
    let mut options = native_options(PathBuf::from(&hooks.config.paths.home), &config);
    options.hooks = hooks;
    options.observer = Arc::new(Journal);
    let providers = native_providers_with_http(providers, options, http);
    if !owned_stdio {
        crate::server::spawn(Box::pin(refresh_limits(Arc::downgrade(&providers.routing))));
    }
    Ok(providers)
}

fn native_options(home: PathBuf, config: &Config) -> NativeOptions {
    let mut options = NativeOptions::new(home);
    options.copilot_enterprise_domain = nonblank_env("VIS_COPILOT_ENTERPRISE_DOMAIN");
    #[cfg(target_os = "macos")]
    if let Some(path) = std::env::var_os("VIS_COPILOT_KEYCHAIN") {
        options.copilot_keychain = vis_llm::native::macos_copilot_keychain(PathBuf::from(path));
    }
    // Public desktop client IDs from the pinned provider registrations.
    options.oauth_clients = [
        (
            "anthropic-coding-plan",
            "9d1c250a-e61b-44d9-88ed-5944d1962f5e",
            None,
        ),
        ("openai-codex", "app_EMoamEEZ73f0CkXaXp7hrann", None),
        ("github-copilot", "Iv1.b507a08c87ecfe98", None),
        (
            "antigravity",
            "1071006060591-tmhssin2h21lcre235vtolojh4g403ep.apps.googleusercontent.com",
            std::env::var("VIS_ANTIGRAVITY_CLIENT_SECRET").ok(),
        ),
    ]
    .into_iter()
    .map(|(provider, id, secret)| {
        (
            provider.into(),
            OAuthClient {
                id: id.into(),
                secret,
            },
        )
    })
    .collect();
    // The operator must supply a client registered for the Vis app URI. Do not
    // send that URI to the stock loopback clients, or change device flows.
    for (provider, id_var, secret_var) in APP_CLIENT_ENV {
        let id = nonblank_env(id_var);
        let secret = nonblank_env(secret_var);
        set_app_client(&mut options, provider, id, secret);
    }
    {
        let RouterConfig { router } = foreign::view(config.expanded());
        let limits: RouterLimits = foreign::view(&router);
        options.timeouts = options.timeouts.overlay(&limits.network);
        options.retry = options.retry.overlay(&limits.rate_limit).router(&router);
    }
    options
}

async fn refresh_limits(routing: std::sync::Weak<dyn Routing>) {
    let interval = std::time::Duration::from_millis(vis_llm_providers::limits::REFRESH_MS);
    while let Some(router) = routing.upgrade() {
        let next = tokio::time::sleep(interval);
        router.refresh_limits().await;
        drop(router);
        next.await;
    }
}

// An owned engine can use an anonymous loopback provider from its working directory.
// Do not expand project environment values or resolve machine credentials for it.
fn owned_loopback(raw: &Value) -> Option<vis_config::ProviderConfig> {
    let mut file = vis_config::ProviderConfig::read(raw);
    file.providers.retain(|entry| {
        entry.api_key.is_none()
            && entry.api_key_command.is_none()
            && vis_llm_providers::presets::preset(&entry.id).is_none()
            && entry.base_url.as_deref().is_some_and(|url| {
                url.parse::<hyper::Uri>().ok().is_some_and(|uri| {
                    matches!(uri.scheme_str(), Some("http" | "https"))
                        && uri.authority().is_some_and(|a| {
                            !a.as_str().contains('@')
                                && a.host()
                                    .trim_matches(['[', ']'])
                                    .parse::<std::net::IpAddr>()
                                    .is_ok_and(|ip| ip.is_loopback())
                        })
                })
            })
    });
    // Headers for native providers are host configuration, not overlay input.
    for entry in &mut file.providers {
        entry.options.remove("llm_headers");
        entry.options.remove("headers");
    }
    (!file.providers.is_empty()).then_some(file)
}

#[cfg(test)]
#[test]
fn owned_overlay_admits_only_anonymous_custom_loopback_providers() {
    let raw = json!({"providers":[
        {"id":"local", "base_url":"http://127.0.0.1:321/v1", "models":["test-model"]},
        {"id":"outside", "base_url":"https://example.invalid/v1"},
        {"id":"user-info", "base_url":"http://x@127.0.0.1:321/v1"},
        {"id":"key", "base_url":"http://127.0.0.1:321/v1", "api_key":"${MACHINE_KEY}"},
        {"id":"command", "base_url":"http://127.0.0.1:321/v1", "api_key_command":["do-not-start"]},
        {"id":"openai", "base_url":"http://127.0.0.1:321/v1"}
    ]});
    let file = owned_loopback(&raw).unwrap();
    assert_eq!(file.providers.len(), 1);
    assert_eq!(file.providers[0].id, "local");
    assert_eq!(file.providers[0].models[0].name, "test-model");
}

const APP_CLIENT_ENV: [(&str, &str, &str); 2] = [
    (
        "anthropic-coding-plan",
        "VIS_ANTHROPIC_APP_CLIENT_ID",
        "VIS_ANTHROPIC_APP_CLIENT_SECRET",
    ),
    (
        "antigravity",
        "VIS_ANTIGRAVITY_APP_CLIENT_ID",
        "VIS_ANTIGRAVITY_APP_CLIENT_SECRET",
    ),
];

fn nonblank_env(key: &str) -> Option<String> {
    let value = std::env::var(key).ok()?;
    (!value.trim().is_empty()).then_some(value)
}

fn set_app_client(
    options: &mut NativeOptions,
    provider: &str,
    id: Option<String>,
    secret: Option<String>,
) {
    if let Some(id) = id {
        options
            .oauth_clients
            .insert(provider.into(), OAuthClient { id, secret });
        options.app_callbacks.insert(provider.into());
    }
}

fn convert(entry: vis_config::ConfiguredProvider) -> ConfiguredProvider {
    let mut given = entry.options;
    if let Some(headers) = given.remove("llm_headers") {
        given.insert("headers".into(), headers);
    }
    ConfiguredProvider {
        id: entry.id,
        base_url: entry.base_url,
        api_style: entry.api_style,
        compatibility: entry.compatibility,
        api_key: entry.api_key,
        api_key_command: entry.api_key_command.map(|command| match command {
            vis_config::Command::Args(args) => args,
            // A scalar is one executable name. Do not evaluate it in a shell.
            vis_config::Command::Shell(name) => vec![name],
        }),
        models: entry
            .models
            .into_iter()
            .map(|model| ConfiguredModel {
                name: model.name,
                api_style: model.api_style,
                context: model.context,
                input_limit: model.input_limit,
                output_limit: model.output_limit,
                options: options(model.options),
            })
            .collect(),
        reasoning_level: entry.reasoning_level,
        reasoning_effort: entry.reasoning_effort,
        options: options(given),
    }
}

/// The options that Vis knows.
fn options<T: DeserializeOwned + Default>(given: BTreeMap<String, Value>) -> T {
    foreign::view(Value::from_iter(given))
}

/// The project of a session: its canonical root, else the session itself. Project providers
/// keep their health under this key, so every turn of the project sees it (rule 6).
pub(in crate::host) fn project_key(facts: &SessionFacts) -> String {
    facts.root.as_deref().map_or_else(
        || facts.session.id.clone(),
        |root| {
            let path = std::path::Path::new(root);
            path.canonicalize()
                .unwrap_or_else(|_| path.into())
                .to_string_lossy()
                .into_owned()
        },
    )
}

/// The model that the project of a session names, else `global`. The host opens
/// no file in the project of a member.
async fn project_default(
    config: &Configuration,
    root: Option<String>,
    is_member: bool,
    global: Option<ModelPin>,
) -> Result<Option<ModelPin>, ApiError> {
    if is_member {
        return Ok(global);
    }
    let Some(root) = root else {
        return Ok(None);
    };
    let mut paths = config.paths.clone();
    paths.root = Some(root);
    let config = Config::read(config.files.clone(), paths, ConfigSources::default())
        .await
        .map_err(config_error)?;
    let chosen: DefaultModel<'_> = foreign::view(config.layer(Tier::Overlay));
    let Some(model) = chosen.default_model.as_deref() else {
        return Ok(global);
    };
    let (provider, model) = match chosen.default_provider.as_deref() {
        Some(provider) => (provider, model),
        None => match model.split_once('/') {
            Some(pair) => pair,
            None => match &global {
                Some(pin) => (pin.provider.as_str(), model),
                None => return Ok(None),
            },
        },
    };
    Ok(Some(ModelPin {
        provider: provider.into(),
        model: model.into(),
    }))
}

struct Hooks {
    config: Configuration,
    owned_root: Option<String>,
    store: Arc<NativeStore>,
    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    runtime: Arc<super::runtime::Installed>,
}

impl Hooks {
    async fn provider_config(&self, config: &Config) -> Result<ProviderConfig, ConfigError> {
        let mut file = config.providers();
        if file.providers.is_empty()
            && let Some(root) = &self.owned_root
        {
            let mut paths = self.config.paths.clone();
            paths.root = Some(root.clone());
            let project =
                Config::read(self.config.files.clone(), paths, ConfigSources::default()).await?;
            if let Some(local) = owned_loopback(project.layer(Tier::Overlay)) {
                file = local;
            }
        }
        let suppressed = config
            .global_raw()
            .get(REMOVED)
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .filter_map(|v| v.as_str().map(str::to_owned))
            .collect::<Vec<_>>();
        file.providers
            .retain(|entry| !suppressed.contains(&entry.id));
        Ok(ProviderConfig {
            providers: file.providers.into_iter().map(convert).collect(),
            tags: TagsOwned {
                default_provider: file.default_provider,
                default_model: file.default_model,
                fallback_provider: file.fallback_provider,
                fallback_model: file.fallback_model,
            },
            suppressed,
            accounts: account_order(&config.global_raw()),
        })
    }

    async fn read(&self) -> Result<Config, ConfigError> {
        Config::read(
            self.config.files.clone(),
            self.config.paths.clone(),
            ConfigSources::default(),
        )
        .await
    }
}

impl HostHooks for Hooks {
    fn configured_fleet(&self) -> ApiFuture<'_, Option<ProviderConfig>> {
        Box::pin(async move {
            let config = self.read().await.map_err(config_error)?;
            self.provider_config(&config)
                .await
                .map(Some)
                .map_err(config_error)
        })
    }

    fn change(&self, change: ConfigChange) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let config = self.read().await.map_err(config_error)?;
            // Start from the unexpanded layer. Do not copy resolved credentials into YAML.
            let raw = config.global_raw();
            config
                .update(Tier::State, |state| update(state, &raw, change))
                .await
                .map_err(config_error)
        })
    }

    fn session_pin(
        &self,
        id: String,
        pin: Option<ModelPin>,
        account: Option<String>,
    ) -> ApiFuture<'_, ()> {
        Box::pin(async move { Ok(self.store.set_model_pin(id, pin, account).await?) })
    }

    fn session_default(
        &self,
        session: &SessionFacts,
        global: Option<ModelPin>,
    ) -> ApiFuture<'_, Option<ModelPin>> {
        let (root, is_member) = (session.root.clone(), session.is_member());
        Box::pin(project_default(&self.config, root, is_member, global))
    }

    fn project_key<'a>(&'a self, session: &'a str) -> ApiFuture<'a, Option<String>> {
        Box::pin(async move {
            let facts = self.store.session_scope(session.into()).await?;
            Ok(facts.as_ref().map(project_key))
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn project_bindings<'a>(
        &'a self,
        session: &'a str,
    ) -> ApiFuture<'a, Option<Arc<dyn vis_gateway_core::extensions::ProviderBindings>>> {
        Box::pin(async move {
            Ok(self
                .runtime
                .provider_scope(session, false)
                .await?
                .map(|lease| -> Arc<dyn vis_gateway_core::extensions::ProviderBindings> { lease }))
        })
    }

    #[cfg(any(
        all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "aarch64", target_arch = "x86_64")
        ),
        all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
    ))]
    fn project_fleet<'a>(
        &'a self,
        session: &'a str,
        probe: vis_gateway_core::services::Probe,
    ) -> ApiFuture<'a, Vec<vis_llm::native::ProjectProviderRow>> {
        Box::pin(async move {
            let Some(lease) = self.runtime.provider_scope(session, false).await? else {
                return Ok(Vec::new());
            };
            Ok(project::fleet(&lease, probe).await)
        })
    }

    // SDK vault handles need a session-scoped issuer. Never treat a handle as an env key.
}

fn config_error(err: ConfigError) -> ApiError {
    if err == ConfigError::Conflict {
        ApiError::new(409, "settings/conflict", err.to_string())
    } else {
        ApiError::new(
            503,
            "configuration-unavailable",
            "The provider configuration cannot be saved.",
        )
    }
}

const ACCOUNTS: &str = "provider_accounts";

/// The model that the settings of a project choose.
#[derive(Default, Deserialize)]
#[serde(default)]
struct DefaultModel<'a> {
    #[serde(borrow, deserialize_with = "word")]
    default_model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    default_provider: Option<Cow<'a, str>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct SavedAccount {
    #[serde(deserialize_with = "trimmed")]
    account: Option<String>,
    #[serde(deserialize_with = "trimmed")]
    label: Option<String>,
}

/// `provider_accounts` from `state.yml`. Rows without a UUID or label are skipped.
fn account_order(raw: &Value) -> AccountOrder {
    raw.get(ACCOUNTS)
        .and_then(Value::as_object)
        .into_iter()
        .flatten()
        .map(|(provider, rows)| {
            let rows = rows.as_array().into_iter().flatten();
            let rows = rows.map(foreign::view).filter_map(|row: SavedAccount| {
                Some(AccountEntry {
                    account: row.account.filter(|id| accounts::valid_id(id))?,
                    label: row.label?,
                })
            });
            (provider.clone(), rows.collect())
        })
        .collect()
}

fn update(state: &mut Value, raw: &Value, change: ConfigChange) {
    if let ConfigChange::Accounts(provider, rows) = change {
        set_accounts(state, &provider, &rows);
        return;
    }
    // Adding or removing changes the machine store, not lower-priority YAML.
    let membership = matches!(change, ConfigChange::Add(_) | ConfigChange::Remove(_));
    let saved: Saved = foreign::view(raw);
    let mut providers = if membership {
        foreign::view::<Saved>(&*state).providers
    } else {
        saved.providers
    };
    let mut removed = saved.removed_providers.clone().unwrap_or_default();
    match change {
        ConfigChange::Add(entry) => {
            removed.retain(|v| v != &entry.id);
            let models = entry.models.into_iter().map(|model| model.name);
            providers.push(json!(NewProvider {
                id: entry.id,
                base_url: entry.base_url,
                api_style: entry.api_style,
                models: models.collect(),
            }));
        }
        ConfigChange::Remove(id) => {
            if foreign::view::<Fallback<'_>>(&*state).provider(&providers) == Some(&id)
                && let Some(fields) = state.as_object_mut()
            {
                fields.remove("fallback_provider");
                fields.remove("fallback_model");
            }
            providers.retain(|entry| !is_provider(entry, &id));
            if !removed.iter().any(|v| v == &id) {
                removed.push(json!(id));
            }
        }
        ConfigChange::Key(id, key) => set_provider(&mut providers, &id, "api_key", key),
        ConfigChange::Secret(id, field, value) => set_provider(&mut providers, &id, field, value),
        ConfigChange::Reasoning(id, field, value) => {
            let field = match field.as_str() {
                "reasoning-level" => "reasoning_level",
                "reasoning-effort" => "reasoning_effort",
                other => other,
            };
            set_provider(&mut providers, &id, field, value);
        } // The tags returned above.
        ConfigChange::Accounts(..) => {}
    }
    if membership && providers.is_empty() {
        if let Some(fields) = state.as_object_mut() {
            fields.remove("providers");
        }
    } else {
        set(state, "providers", Value::Array(providers));
    }
    if saved.removed_providers.as_ref() != Some(&removed)
        && (!removed.is_empty() || raw.get(REMOVED).is_some())
    {
        set(state, REMOVED, Value::Array(removed));
    }
}

/// `router` of the configuration. The router reads its other keys itself.
#[derive(Default, Deserialize)]
#[serde(default)]
struct RouterConfig {
    router: Value,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct RouterLimits {
    #[serde(deserialize_with = "foreign::object")]
    network: NetworkTimeouts,
    rate_limit: Value,
}

/// The provider lists of `state.yml`. An entry keeps the keys that Vis does not know.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Saved {
    #[serde(deserialize_with = "foreign::values")]
    providers: Vec<Value>,
    #[serde(deserialize_with = "listed")]
    removed_providers: Option<Vec<Value>>,
}

/// The rows of a list as they are. `None` when it is not a list.
fn listed<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Vec<Value>>, D::Error> {
    let Value::Array(rows) = Value::deserialize(from)? else {
        return Ok(None);
    };
    Ok(Some(rows))
}

/// A provider that the user adds in Settings.
#[derive(Serialize)]
struct NewProvider {
    id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    base_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    api_style: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    models: Vec<String>,
}

/// The model that Vis takes when the default does not answer.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Fallback<'a> {
    /// `provider/model`.
    #[serde(borrow, deserialize_with = "word")]
    fallback_model: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "word")]
    fallback_provider: Option<Cow<'a, str>>,
}

impl Fallback<'_> {
    /// The provider of the fallback, when `providers` can name it.
    fn provider(&self, providers: &[Value]) -> Option<&str> {
        let model = self.fallback_model.as_deref();
        model
            .and_then(|model| model.split_once('/'))
            .map(|(prefix, _)| prefix.trim())
            .filter(|prefix| providers.iter().any(|entry| is_provider(entry, prefix)))
            .or_else(|| self.fallback_provider.as_deref().map(str::trim))
    }
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Named<'a> {
    #[serde(borrow, deserialize_with = "word")]
    id: Option<Cow<'a, str>>,
}

fn is_provider(entry: &Value, id: &str) -> bool {
    foreign::view::<Named<'_>>(entry).id.as_deref() == Some(id)
}

/// Set one key of `state.yml`. The file keeps the keys that Vis does not know.
fn set(state: &mut Value, key: &str, value: Value) {
    if state.is_null() {
        *state = Value::Object(Map::new());
    }
    if let Some(fields) = state.as_object_mut() {
        fields.insert(key.into(), value);
    }
}

fn set_accounts(state: &mut Value, provider: &str, rows: &[AccountEntry]) {
    if !state.get(ACCOUNTS).is_some_and(Value::is_object) {
        set(state, ACCOUNTS, Value::Object(Map::new()));
    }
    let Some(all) = state.get_mut(ACCOUNTS).and_then(Value::as_object_mut) else {
        return;
    };
    if rows.is_empty() {
        all.remove(provider);
    } else {
        let rows: Vec<Value> = rows
            .iter()
            .map(|row| json!({"account": row.account, "label": row.label}))
            .collect();
        all.insert(provider.into(), json!(rows));
    }
    if all.is_empty()
        && let Some(fields) = state.as_object_mut()
    {
        fields.remove(ACCOUNTS);
    }
}

fn set_provider(providers: &mut Vec<Value>, id: &str, key: &str, value: Option<String>) {
    if let Some(entry) = providers.iter_mut().find(|entry| is_provider(entry, id)) {
        if let Some(value) = value {
            set(entry, key, Value::String(value));
        } else if let Some(fields) = entry.as_object_mut() {
            fields.remove(key);
        }
    } else if let Some(value) = value {
        providers.push(json!({"id":id, (key):value}));
    }
}

/// The measurements of one request, and the step that sent it.
#[derive(Serialize)]
struct Traffic<'a> {
    #[serde(flatten)]
    data: Value,
    turn_id: &'a str,
    iteration: u64,
}

struct Journal;
impl Observer for Journal {
    fn traffic_detail(&self) -> Option<bool> {
        match std::env::var("VIS_LLM_METRICS").as_deref() {
            Ok("1") => Some(false),
            Ok("detail") => Some(true),
            _ => None,
        }
    }

    fn traffic(&self, run: &Run, iteration: u64, data: Value) {
        let report = json!(Traffic {
            data,
            turn_id: &run.turn_id,
            iteration,
        });
        glog!(session = run.session_id; "LLM transport {report}");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn the_project_of_a_member_names_no_default_model() {
        let files = vis_config::MemoryConfigFiles::default();
        let text = "default_provider: p\ndefault_model: m\n";
        files
            .values
            .lock()
            .text
            .insert("/work/.vis/config.yml".into(), text.into());
        let config = Configuration {
            files: Arc::new(files),
            ..Default::default()
        };
        let mut seen = Vec::new();
        for is_member in [false, true] {
            let root = Some("/work".to_owned());
            let pin = project_default(&config, root, is_member, None)
                .await
                .unwrap();
            seen.push(pin.map(|pin| pin.model));
        }
        assert_eq!(seen, [Some("m".into()), None]);
    }

    #[test]
    fn app_client_replaces_only_the_explicit_registration() {
        let mut options = NativeOptions::new(PathBuf::from("unused"));
        options.oauth_clients.insert(
            "antigravity".into(),
            OAuthClient {
                id: "stock".into(),
                secret: Some("stock-secret".into()),
            },
        );
        set_app_client(&mut options, "antigravity", None, Some("unused".into()));
        assert_eq!(options.oauth_clients["antigravity"].id, "stock");
        assert!(!options.app_callbacks.contains("antigravity"));
        set_app_client(&mut options, "antigravity", Some("app".into()), None);
        assert_eq!(options.oauth_clients["antigravity"].id, "app");
        assert!(options.oauth_clients["antigravity"].secret.is_none());
        assert!(options.app_callbacks.contains("antigravity"));
    }

    #[test]
    fn host_provider_yaml_headers_reach_the_native_definition() {
        let raw = vis_config::yaml::read(
            "providers:\n  - id: test\n    llm_headers:\n      X-Test-Header: test-value\n",
        )
        .unwrap();
        vis_config::validate(&raw).unwrap();
        let entry = vis_config::ProviderConfig::read(&raw).providers.remove(0);
        assert_eq!(
            convert(entry).definition().extra_headers,
            [("x-test-header".into(), "test-value".into())].into()
        );
    }

    #[test]
    fn owned_provider_overlay_cannot_set_native_headers() {
        for key in ["llm_headers", "headers"] {
            let mut raw = json!({"providers": [{
                "id": "test",
                "base_url": "http://127.0.0.1:1234"
            }]});
            raw["providers"][0][key] = json!({"X-Test-Header": "test-value"});
            let entry = owned_loopback(&raw).unwrap().providers.remove(0);
            assert!(
                convert(entry).definition().extra_headers.is_empty(),
                "{key}"
            );
        }
    }

    #[test]
    fn credential_command_scalar_is_not_shell_source() {
        let entry = serde_json::from_value(json!({
            "id":"test", "api_key_command":"name with spaces; other-name"
        }))
        .unwrap();
        assert_eq!(
            convert(entry).api_key_command,
            Some(vec!["name with spaces; other-name".into()])
        );
    }

    #[test]
    fn provider_edits_keep_other_state_and_unexpanded_credentials() {
        let global = json!({"providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}"}]});
        let mut state = json!({"agent_name":"Test"});
        update(
            &mut state,
            &global,
            ConfigChange::Reasoning(
                "openai".into(),
                "reasoning_level".into(),
                Some("deep".into()),
            ),
        );
        assert_eq!(
            state,
            json!({"agent_name":"Test","providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}","reasoning_level":"deep"}]})
        );
        let raw = state.clone();
        update(&mut state, &raw, ConfigChange::Remove("openai".into()));
        assert_eq!(state[REMOVED], json!(["openai"]));
        assert!(state.get("providers").is_none());
        assert!(vis_config::validate(&state).is_ok());
        let raw = state.clone();
        update(
            &mut state,
            &raw,
            ConfigChange::Add(Box::new(ConfiguredProvider {
                id: "openai".into(),
                ..ConfiguredProvider::default()
            })),
        );
        assert_eq!(state[REMOVED], json!([]));
    }

    #[test]
    fn account_rows_round_trip_through_state_and_keep_providers() {
        let a = "aaaaaaaa-0000-4000-8000-000000000000";
        let b = "bbbbbbbb-0000-4000-8000-000000000000";
        let global = json!({"providers":[{"id":"openai","api_key":"${OPENAI_API_KEY}"}]});
        let mut state = json!({"agent_name":"Test"});
        let rows = vec![
            AccountEntry {
                account: b.into(),
                label: "work".into(),
            },
            AccountEntry {
                account: a.into(),
                label: "private".into(),
            },
        ];
        update(
            &mut state,
            &global,
            ConfigChange::Accounts("openai-codex".into(), rows.clone()),
        );
        assert_eq!(
            state,
            json!({"agent_name":"Test","provider_accounts":{"openai-codex":[
                {"account":b,"label":"work"},{"account":a,"label":"private"}]}})
        );
        assert_eq!(account_order(&state)["openai-codex"], rows);
        let mut bad = state.clone();
        bad[ACCOUNTS]["zai"] = json!([{"account":"../x","label":"a"},{"account":a,"label":" "}]);
        assert!(account_order(&bad)["zai"].is_empty());
        let raw = state.clone();
        update(
            &mut state,
            &raw,
            ConfigChange::Accounts("openai-codex".into(), Vec::new()),
        );
        assert_eq!(state, json!({"agent_name":"Test"}));
    }

    #[test]
    fn an_access_key_pair_is_saved_next_to_the_api_key_and_cleared() {
        let id = "alibaba-coding-plan";
        let mut state = json!({});
        for change in [
            ConfigChange::Key(id.into(), Some("sk-test".into())),
            ConfigChange::Secret(id.into(), "access_key_id", Some("LTAI-test".into())),
            ConfigChange::Secret(id.into(), "access_key_secret", Some("secret".into())),
        ] {
            let raw = state.clone();
            update(&mut state, &raw, change);
        }
        assert_eq!(
            state["providers"],
            json!([{"id":id,"api_key":"sk-test","access_key_id":"LTAI-test","access_key_secret":"secret"}])
        );
        assert!(vis_config::validate(&state).is_ok());
        let read = vis_config::ProviderConfig::read(&state);
        assert_eq!(read.providers[0].options["access_key_secret"], "secret");
        for field in ["access_key_id", "access_key_secret"] {
            let raw = state.clone();
            update(
                &mut state,
                &raw,
                ConfigChange::Secret(id.into(), field, None),
            );
        }
        assert_eq!(state["providers"], json!([{"id":id,"api_key":"sk-test"}]));
    }

    #[test]
    fn membership_does_not_copy_global_providers_into_state() {
        let global = json!({"providers":[{"id":"manual","api_key":"${MANUAL_KEY}"}]});
        let mut state = json!({});
        update(
            &mut state,
            &global,
            ConfigChange::Add(Box::new(ConfiguredProvider {
                id: "ollama".into(),
                ..ConfiguredProvider::default()
            })),
        );
        assert_eq!(state["providers"], json!([{"id":"ollama"}]));
        state["fallback_provider"] = json!("manual");
        state["fallback_model"] = json!("ollama/model");
        update(&mut state, &global, ConfigChange::Remove("ollama".into()));
        assert_eq!(state, json!({REMOVED:["ollama"]}));
    }
}
